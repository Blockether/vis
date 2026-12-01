package com.blockether.vis.inference.qwen;

import static com.blockether.vis.inference.qwen.QwenGenerator.HIDDEN;
import static com.blockether.vis.inference.qwen.QwenGenerator.WIDTH;

import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession.RunOptions;
import com.blockether.vis.inference.Tensors;
import java.util.Arrays;

/** Makes embedding rows for a text chunk or a reference recording. */
public final class QwenPrompt {
  /** The talker input and the pad row that each later input adds. */
  public record Prefill(float[] embeds, int rows, float[] pad) {}

  private QwenPrompt() {}

  /** Embed the codec prompt and replace its speaker row for an imported voice. */
  public static float[] codec(QwenGraphs graphs, long[] ids, float[] speaker, int speakerRow,
      RunOptions options) throws OrtException {
    var rows = embed(graphs, graphs.codec, ids, options);
    if (speaker != null) {
      System.arraycopy(speaker, 0, rows, speakerRow * HIDDEN, HIDDEN);
    }
    return rows;
  }

  /** Embed role, speaker, text and optional reference rows for the first talker call. */
  public static Prefill prefill(QwenGraphs graphs, long[] ids, float[] codec, long[] specialIds,
      long[] referenceIds, float[] steps, RunOptions options) throws OrtException {
    var text = embed(graphs, graphs.text, ids, options);
    var special = embed(graphs, graphs.text, specialIds, options);
    int n = codec.length / HIDDEN;
    int r = referenceIds.length;
    var reference = r == 0 ? null : embed(graphs, graphs.text, referenceIds, options);
    int m = steps == null ? 0 : steps.length / HIDDEN;
    int start = 3 + n - 1;
    int end = start + r + ids.length - 8;
    int rows = end + 2 + m;
    var out = new float[rows * HIDDEN];
    System.arraycopy(text, 0, out, 0, 3 * HIDDEN);
    for (int j = 0; j < n - 1; j++) {
      add(out, 3 + j, special, j < n - 2 ? 2 : 0, codec, j);
    }
    for (int i = 0; i < r; i++) {
      add(out, start + i, reference, i, codec, n - 2);
    }
    for (int i = 0; i < ids.length - 8; i++) {
      add(out, start + r + i, text, 3 + i, codec, n - 2);
    }
    add(out, end, special, 1, codec, n - 2);
    add(out, end + 1, special, 2, codec, n - 1);
    for (int k = 0; k < m; k++) {
      add(out, end + 2 + k, steps, k, special, 2);
    }
    return new Prefill(out, rows, Arrays.copyOfRange(special, 2 * HIDDEN, 3 * HIDDEN));
  }

  private static void add(float[] out, int k, float[] a, int i, float[] b, int j) {
    for (int x = 0; x < HIDDEN; x++) {
      out[k * HIDDEN + x] = a[i * HIDDEN + x] + b[j * HIDDEN + x];
    }
  }

  private static float[] embed(QwenGraphs graphs, QwenGraphs.Graph graph, long[] ids,
      RunOptions options) throws OrtException {
    try (var input = Tensors.of(graphs.env, ids, 1, ids.length)) {
      return graph.read(input, options);
    }
  }

  /** Embed the codec frames of a reference recording. */
  public static float[] referenceSteps(QwenGraphs graphs, long[][] frames, RunOptions options)
      throws OrtException {
    var data = Tensors.longs(frames.length * WIDTH);
    for (var frame : frames) {
      data.put(frame);
    }
    try (var input = Tensors.of(graphs.env, data, frames.length, WIDTH)) {
      return graphs.residual.read(input, options);
    }
  }
}
