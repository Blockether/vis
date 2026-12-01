package com.blockether.vis.inference.decisions;

import ai.onnxruntime.OnnxJavaType;
import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import com.blockether.vis.inference.Tensors;
import java.nio.ByteBuffer;
import java.nio.LongBuffer;
import java.util.List;
import java.util.Map;

/** Fill tensors and read classification scores for the FP32 decision graphs. */
public final class DecisionRunner {
  private DecisionRunner() {}

  /** A question after the caller builds and tokenizes its prompt. */
  public record Row(List<? extends Number> ids, List<? extends Number> markers, long code) {}

  /** Laya option and action scores, in question order. */
  public record Heads(float[][] logits, float[][] actions) {}

  private record Batch(LongBuffer ids, LongBuffer attention, LongBuffer markers,
                       long[] inputShape, long[] markerShape) {}

  private static void put(LongBuffer buffer, List<? extends Number> values) {
    for (Number value : values) {
      buffer.put(value.longValue());
    }
  }

  private static void fill(LongBuffer buffer, int count, long value) {
    for (int i = 0; i < count; i++) {
      buffer.put(value);
    }
  }

  private static Batch pad(List<Row> rows, long padId) {
    int n = rows.size();
    int width = 0;
    int markerWidth = 0;
    for (Row row : rows) {
      width = Math.max(width, row.ids.size());
      markerWidth = Math.max(markerWidth, row.markers.size());
    }
    LongBuffer ids = Tensors.longs(Math.multiplyExact(n, width));
    LongBuffer attention = Tensors.longs(Math.multiplyExact(n, width));
    LongBuffer markers = Tensors.longs(Math.multiplyExact(n, markerWidth));
    for (Row row : rows) {
      int tokenCount = row.ids.size();
      put(ids, row.ids);
      fill(ids, width - tokenCount, padId);
      fill(attention, tokenCount, 1);
      fill(attention, width - tokenCount, 0);
      put(markers, row.markers);
      fill(markers, markerWidth - row.markers.size(), 0);
    }
    return new Batch(ids, attention, markers, new long[]{n, width}, new long[]{n, markerWidth});
  }

  private static ByteBuffer markerMask(List<Row> rows, int width) {
    ByteBuffer mask = ByteBuffer.allocateDirect(Math.multiplyExact(rows.size(), width));
    for (Row row : rows) {
      for (int i = 0; i < width; i++) {
        mask.put((byte) (i < row.markers.size() ? 1 : 0));
      }
    }
    return mask.rewind();
  }

  private static float[][] scores(OrtSession.Result outputs, String name) throws OrtException {
    return (float[][]) outputs.get(name).orElseThrow().getValue();
  }

  /** Run Laya once with padded questions, and return both score heads. */
  public static Heads laya(OrtEnvironment env, OrtSession session, List<Row> rows, long padId)
      throws OrtException {
    Batch batch = pad(rows, padId);
    LongBuffer codes = Tensors.longs(rows.size());
    for (Row row : rows) {
      codes.put(row.code);
    }
    try (OnnxTensor ids = Tensors.of(env, batch.ids, batch.inputShape);
         OnnxTensor attention = Tensors.of(env, batch.attention, batch.inputShape);
         OnnxTensor markers = Tensors.of(env, batch.markers, batch.markerShape);
         OnnxTensor mask = OnnxTensor.createTensor(env,
             markerMask(rows, Math.toIntExact(batch.markerShape[1])), batch.markerShape,
             OnnxJavaType.BOOL);
         OnnxTensor types = Tensors.of(env, codes, rows.size());
         OrtSession.Result outputs = session.run(Map.of("input_ids", ids,
             "attention_mask", attention, "marker_pos", markers, "marker_mask", mask,
             "qtype", types))) {
      return new Heads(scores(outputs, "logits"), scores(outputs, "act_logits"));
    }
  }

  /** Run one bounded GLiNER batch and return its score rows. */
  public static float[][] gliner(OrtEnvironment env, OrtSession session, List<Row> rows, long padId)
      throws OrtException {
    Batch batch = pad(rows, padId);
    try (OnnxTensor ids = Tensors.of(env, batch.ids, batch.inputShape);
         OnnxTensor attention = Tensors.of(env, batch.attention, batch.inputShape);
         OnnxTensor markers = Tensors.of(env, batch.markers, batch.markerShape);
         OrtSession.Result outputs = session.run(Map.of("input_ids", ids,
             "attention_mask", attention, "label_indices", markers))) {
      return scores(outputs, "logits");
    }
  }

  private static OnnxTensor tokens(OrtEnvironment env, List<? extends Number> values)
      throws OrtException {
    LongBuffer buffer = Tensors.longs(values.size());
    put(buffer, values);
    return Tensors.of(env, buffer, 1, values.size());
  }

  /** Run one question at a time without padding for a causal decision graph. */
  public static float[][] causal(OrtEnvironment env, OrtSession session, List<Row> rows,
                                 boolean decision2) throws OrtException {
    float[][] result = new float[rows.size()][];
    int i = 0;
    for (Row row : rows) {
      try (OnnxTensor ids = tokens(env, row.ids)) {
        if (decision2) {
          try (OnnxTensor candidates = tokens(env, row.markers);
               OnnxTensor query = Tensors.of(env, Tensors.longs(1).put(row.code), 1);
               OrtSession.Result outputs = session.run(Map.of("input_ids", ids,
                   "candidate_positions", candidates, "query_positions", query))) {
            result[i++] = scores(outputs, "logits")[0];
          }
        } else {
          try (OrtSession.Result outputs = session.run(Map.of("input_ids", ids))) {
            result[i++] = scores(outputs, "logits")[0];
          }
        }
      }
    }
    return result;
  }
}
