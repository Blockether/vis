package com.blockether.vis.inference.vibevoice;

import ai.onnxruntime.OnnxJavaType;
import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import com.blockether.vis.inference.Tensors;
import java.nio.FloatBuffer;
import java.nio.LongBuffer;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;

/** The shared VibeVoice ASR sessions. Each request owns its decoder state. */
public final class AsrModel {
  private final OrtEnvironment env;
  private final OrtSession encoder;
  private final OrtSession decoder;
  private final KvCache kv;
  private final boolean pinToken;
  private final Set<String> decoderOutputs;
  private final int heads;
  private final int headDim;
  private final int hidden;
  private final int frames;
  private final int window;
  private final int maxChunkTokens;
  private final long[] speechIds;
  private final long chunkEnd;
  private final long eos;
  private final double noiseStd;

  /** A shared model, with the dimensions and IDs of its installed graphs. */
  public AsrModel(OrtEnvironment env, OrtSession encoder, OrtSession decoder, int layers, int heads,
      int headDim, int hidden, int frames, int window, int maxChunkTokens, long speechStart,
      long speechPad, long speechEnd, long chunkEnd, long eos, double noiseStd) throws OrtException {
    this.env = env;
    this.encoder = encoder;
    this.decoder = decoder;
    kv = new KvCache(layers);
    pinToken = VoiceRuntime.hasOutput(decoder, "token", OnnxJavaType.INT64, 1);
    var names = new LinkedHashSet<>(decoder.getOutputNames());
    // The graph uses logits to select the token. Java does not need the logits.
    names.remove("logits");
    if (pinToken) {
      names.remove("token");
    }
    decoderOutputs = Collections.unmodifiableSet(names);
    this.heads = heads;
    this.headDim = headDim;
    this.hidden = hidden;
    this.frames = frames;
    this.window = window;
    this.maxChunkTokens = maxChunkTokens;
    this.chunkEnd = chunkEnd;
    this.eos = eos;
    this.noiseStd = noiseStd;
    speechIds = new long[frames + 2];
    Arrays.fill(speechIds, speechPad);
    speechIds[0] = speechStart;
    speechIds[frames + 1] = speechEnd;
  }

  /** Create the request state. The caller owns it and any run options. */
  public Stream newStream(long seed, OrtSession.RunOptions options, int maxPositions)
      throws OrtException {
    var stream = new Stream(seed, options, maxPositions);
    try {
      stream.open();
      return stream;
    } catch (OrtException | RuntimeException | Error failure) {
      try {
        stream.close();
      } catch (RuntimeException | Error closeError) {
        failure.addSuppressed(closeError);
      }
      throw failure;
    }
  }

  /** A live request reached the language-model context limit. */
  public static final class ContextLimit extends RuntimeException {
    private static final long serialVersionUID = 1L;

    private ContextLimit() {
      super("ASR context limit reached");
    }
  }

  /** The KV cache and small input tensors for one ASR request. */
  public final class Stream implements AutoCloseable {
    private final long[] noise;
    private final OrtSession.RunOptions options;
    private final int maxPositions;
    // The tensors read these buffers directly. Only this stream writes them between runs.
    private final FloatBuffer audio = Tensors.floats(window);
    private final FloatBuffer eps = Tensors.floats(Math.multiplyExact(frames, 64));
    private final FloatBuffer scale = Tensors.floats(1);
    private final LongBuffer token = Tensors.longs(1);
    private final LongBuffer prediction = pinToken ? Tensors.longs(1) : null;
    private final Map<String, OnnxTensor> decodeInputs = new HashMap<>();
    private Map<String, OnnxTensor> encodeInputs;
    private OnnxTensor emptyKv;
    private OnnxTensor noSpeech;
    private OnnxTensor audioTensor;
    private OnnxTensor epsTensor;
    private OnnxTensor scaleTensor;
    private OnnxTensor tokenTensor;
    private OnnxTensor speechTokens;
    private OnnxTensor predictionTensor;
    private Map<String, OnnxTensor> pinned;
    private OrtSession.Result result;
    private int positions;

    private Stream(long seed, OrtSession.RunOptions options, int maxPositions) {
      noise = Noise.state(seed);
      this.options = options;
      this.maxPositions = maxPositions;
    }

    private void open() throws OrtException {
      emptyKv = Tensors.of(env, new float[0], 1, heads, 0, headDim);
      noSpeech = Tensors.of(env, Tensors.floats(hidden), 1, 1, hidden);
      audioTensor = Tensors.of(env, audio, 1, window);
      epsTensor = Tensors.of(env, eps, 1, frames, 64);
      scaleTensor = Tensors.of(env, scale, 1);
      tokenTensor = Tensors.of(env, token, 1, 1);
      speechTokens = Tensors.of(env, speechIds, 1, speechIds.length);
      if (pinToken) {
        predictionTensor = Tensors.of(env, prediction, 1);
        pinned = Map.of("token", predictionTensor);
      } else {
        pinned = Map.of();
      }
      encodeInputs = Map.of("audio", audioTensor, "noise", epsTensor, "noise_scale", scaleTensor);
    }

    /** Evaluate the prompt once, before the first window. */
    public void start(long[] prompt) throws OrtException {
      try (var ids = Tensors.of(env, prompt, 1, prompt.length)) {
        decode(ids, noSpeech, prompt.length);
      }
    }

    /** Whether the request has evaluated its prompt. */
    public boolean started() {
      return result != null;
    }

    /** Read one padded model window from {@code samples}, and return its text token IDs. */
    public long[] step(float[] samples, int offset, boolean keepContext) throws OrtException {
      int n = Math.min(window, samples.length - offset);
      audio.put(0, samples, offset, n);
      for (int i = n; i < window; i++) {
        audio.put(i, 0.0f);
      }
      scale.put(0, (float) (noiseStd * Noise.gaussian(noise)));
      Noise.fill(noise, eps);
      try (var encoded = Tensors.run(encoder, encodeInputs, options)) {
        decode(speechTokens, VoiceRuntime.output(encoded, "features"), speechIds.length);
      }

      long[] tokens = new long[maxChunkTokens];
      int count = 0;
      while (count < tokens.length) {
        long value = (pinToken ? prediction
            : Tensors.readLongs(VoiceRuntime.output(result, "token"))).get(0);
        if (value == chunkEnd || value == eos) {
          break;
        }
        tokens[count++] = value;
        decodeToken(value);
      }
      if (keepContext) {
        decodeToken(chunkEnd);
      }
      return Arrays.copyOf(tokens, count);
    }

    private void decodeToken(long value) throws OrtException {
      token.put(0, value);
      decode(tokenTensor, noSpeech, 1);
    }

    private void decode(OnnxTensor tokens, OnnxTensor speech, int length) throws OrtException {
      positions += length;
      if (maxPositions > 0 && positions > maxPositions) {
        throw new ContextLimit();
      }
      decodeInputs.put("input_ids", tokens);
      decodeInputs.put("speech", speech);
      var old = result;
      if (old == null) {
        kv.feedEmpty(decodeInputs, emptyKv);
      } else {
        kv.feed(decodeInputs, old);
      }
      // The input cache belongs to the old result until the new run returns.
      result = Tensors.run(decoder, decodeInputs, decoderOutputs, pinned, options);
      if (old != null) {
        old.close();
      }
    }

    /** Release the current decoder result and all request input tensors. */
    @Override
    public void close() {
      if (result != null) {
        result.close();
        result = null;
      }
      for (var input : new OnnxTensor[] {predictionTensor, speechTokens, tokenTensor, scaleTensor, epsTensor,
          audioTensor, noSpeech, emptyKv}) {
        if (input != null && !input.isClosed()) {
          input.close();
        }
      }
    }
  }
}
