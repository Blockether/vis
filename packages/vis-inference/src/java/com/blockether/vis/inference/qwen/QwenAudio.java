package com.blockether.vis.inference.qwen;

import static com.blockether.vis.inference.qwen.QwenGenerator.WIDTH;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession.RunOptions;
import com.blockether.vis.inference.Tensors;
import java.util.Map;

/** Converts between 24 kHz samples and Qwen codec frames. */
public final class QwenAudio {
  private static final int FRAME_SAMPLES = 1920;
  private static final int DECODE_WINDOW = 240;
  private static final int DECODE_CONTEXT = 72;
  private static final int ENCODE_WINDOW = 24000;
  private static final int ENCODE_STRIDE = 12;

  private QwenAudio() {}

  /** Decode windows with their prior context; drop the samples of the reference. */
  public static float[] decode(QwenGraphs graphs, long[][] frames, long[][] context,
      RunOptions options) throws OrtException {
    int before = context == null ? 0 : Math.min(DECODE_CONTEXT, context.length);
    int n = before + frames.length;
    if (frames.length == 0) {
      return new float[0];
    }
    var samples = new float[frames.length * FRAME_SAMPLES];
    var codes = Tensors.longs(Math.min(n, DECODE_WINDOW + DECODE_CONTEXT) * WIDTH);
    for (int start = 0; start < n; start += DECODE_WINDOW) {
      int from = Math.max(0, start - DECODE_CONTEXT);
      int end = Math.min(n, start + DECODE_WINDOW);
      codes.clear().limit((end - from) * WIDTH);
      for (int i = from; i < end; i++) {
        codes.put(i < before ? context[context.length - before + i] : frames[i - before]);
      }
      try (var input = Tensors.of(graphs.env, codes, 1, end - from, WIDTH);
           var result = graphs.decoder.run(Map.of("codes", input), options)) {
        var audio = Tensors.readFloats(QwenGraphs.tensor(result, "audio"));
        int keep = Math.max(before, start);
        int skip = (keep - from) * FRAME_SAMPLES;
        int length = Math.min(audio.remaining() - skip, (end - keep) * FRAME_SAMPLES);
        if (length > 0) {
          audio.get(skip, samples, (keep - before) * FRAME_SAMPLES, length);
        }
      }
    }
    return samples;
  }

  /** Encode the speaker vector of a reference recording. */
  public static float[] speaker(QwenGraphs graphs, float[] samples, RunOptions options)
      throws OrtException {
    try (var input = Tensors.of(graphs.env, samples, 1, samples.length)) {
      return graphs.speaker.read(input, options);
    }
  }

  /** Encode one frame for each started 80 ms of the recording. */
  public static long[][] encode(QwenGraphs graphs, float[] samples, RunOptions options)
      throws OrtException {
    int total = (int) Math.ceil(samples.length / (double) FRAME_SAMPLES);
    var frames = new long[total][];
    if (total == 0) {
      return frames;
    }
    var window = Tensors.floats(ENCODE_WINDOW);
    try (var input = Tensors.of(graphs.env, window, 1, 1, ENCODE_WINDOW)) {
      var feeds = Map.of("audio", input);
      for (int first = 0; first < total; first += ENCODE_STRIDE) {
        int start = first * FRAME_SAMPLES;
        int length = Math.min(ENCODE_WINDOW, samples.length - start);
        window.put(0, samples, start, length);
        for (int i = length; i < ENCODE_WINDOW; i++) {
          window.put(i, 0);
        }
        try (var result = graphs.encoder.run(feeds, options)) {
          var codes = Tensors.readLongs((OnnxTensor) result.get(0));
          int end = Math.min(total, first + ENCODE_STRIDE);
          for (int i = first; i < end; i++) {
            frames[i] = new long[WIDTH];
            codes.get(frames[i]);
          }
        }
      }
    }
    return frames;
  }
}
