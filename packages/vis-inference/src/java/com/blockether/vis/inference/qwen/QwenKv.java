package com.blockether.vis.inference.qwen;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession.Result;
import ai.onnxruntime.OrtSession.RunOptions;
import com.blockether.vis.inference.Tensors;
import java.util.HashMap;
import java.util.Map;

/** Keeps the cache of one generation in native memory. */
final class QwenKv implements AutoCloseable {
  final Map<String, OnnxTensor> feeds = new HashMap<>();
  private final QwenGraphs.Graph graph;
  private final int inputOffset;
  private final int outputOffset;
  private final OnnxTensor empty;
  private Result previous;

  QwenKv(QwenGraphs graphs, QwenGraphs.Graph graph, int inputOffset, int outputOffset)
      throws OrtException {
    this.graph = graph;
    this.inputOffset = inputOffset;
    this.outputOffset = outputOffset;
    empty = Tensors.of(graphs.env, Tensors.floats(0), 1, 8, 0, 128);
    reset();
  }

  void reset() {
    if (previous != null) {
      previous.close();
      previous = null;
    }
    for (int i = inputOffset; i < graph.inputs.length; i++) {
      feeds.put(graph.inputs[i], empty);
    }
  }

  Result run(RunOptions options) throws OrtException {
    var result = graph.run(feeds, options);
    var old = previous;
    previous = result;
    if (old != null) {
      old.close();
    }
    return result;
  }

  void advance() {
    for (int i = inputOffset; i < graph.inputs.length; i++) {
      feeds.put(graph.inputs[i], (OnnxTensor) previous.get(i - inputOffset + outputOffset));
    }
  }

  @Override
  public void close() {
    try {
      if (previous != null) {
        previous.close();
      }
    } finally {
      empty.close();
    }
  }
}
