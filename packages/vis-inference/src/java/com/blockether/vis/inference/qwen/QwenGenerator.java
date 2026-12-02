package com.blockether.vis.inference.qwen;

import static com.blockether.vis.inference.qwen.QwenSampling.RESIDUAL_VOCAB;
import static com.blockether.vis.inference.qwen.QwenSampling.TEMPERATURE;
import static com.blockether.vis.inference.qwen.QwenSampling.TOP_K;
import static com.blockether.vis.inference.qwen.QwenSampling.VOCAB;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession.Result;
import ai.onnxruntime.OrtSession.RunOptions;
import com.blockether.vis.inference.Tensors;
import java.nio.FloatBuffer;
import java.nio.LongBuffer;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.IntConsumer;

/** Runs the Qwen talker and code predictor one frame at a time. */
public final class QwenGenerator {
  static final int HIDDEN = 2048;
  static final int GROUPS = 15;
  static final int WIDTH = GROUPS + 1;

  private final QwenGraphs graphs;
  private final RunOptions options;
  private final long[] noise;
  private final QwenSampling sampling = new QwenSampling();
  private final FloatBuffer hidden = Tensors.floats(HIDDEN);

  private QwenGenerator(QwenGraphs graphs, long[] noise, RunOptions options) {
    this.graphs = graphs;
    this.noise = noise;
    this.options = options;
  }

  /** Make up to {@code limit} frames from the prompt. The noise state advances in place. */
  public static long[][] generate(QwenGraphs graphs, QwenPrompt.Prefill prompt,
      int eos, int limit, long[] noise, IntConsumer report, RunOptions options) throws OrtException {
    return new QwenGenerator(graphs, noise, options).generate(prompt, eos, limit, report);
  }

  private long[][] generate(QwenPrompt.Prefill prompt, int eos, int limit, IntConsumer report)
      throws OrtException {
    var history = new int[limit];
    int rows = prompt.rows();
    var mask = Tensors.longs(rows + limit);
    for (int i = 0; i < mask.capacity(); i++) {
      mask.put(i, 1);
    }
    try (var talker = new QwenKv(graphs, graphs.talker, 3, 2)) {
      var result = prefill(talker, prompt, mask);
      int code = draw(result, rows, history, 0, eos);
      if (code == eos || limit == 0) {
        return new long[0][];
      }
      return generateFrames(talker, prompt, mask, result, code, history, eos, report);
    }
  }

  private Result prefill(QwenKv talker, QwenPrompt.Prefill prompt, LongBuffer mask)
      throws OrtException {
    int rows = prompt.rows();
    var positions = Tensors.longs(3 * rows);
    for (int i = 0; i < 3 * rows; i++) {
      positions.put(i, i % rows);
    }
    mask.limit(rows);
    try (var attention = Tensors.of(graphs.env, mask, 1, rows);
         var input = Tensors.of(graphs.env, prompt.embeds(), 1, rows, HIDDEN);
         var pos = Tensors.of(graphs.env, positions, 3, 1, rows)) {
      talker.feeds.put("attention_mask", attention);
      talker.feeds.put("inputs_embeds", input);
      talker.feeds.put("position_ids", pos);
      return talker.run(options);
    }
  }

  private int draw(Result result, int rows, int[] history, int size, int eos) {
    var logits = Tensors.readFloats((OnnxTensor) result.get(0));
    return sampling.first(logits, (rows - 1) * VOCAB, history, size, eos, noise);
  }

  private long[][] generateFrames(QwenKv talker, QwenPrompt.Prefill prompt, LongBuffer mask,
      Result result, int code, int[] history, int eos, IntConsumer report) throws OrtException {
    var frames = new ArrayList<long[]>();
    var next = Tensors.floats(HIDDEN);
    var positions = Tensors.longs(3);
    var frameCodes = Tensors.longs(WIDTH);
    int rows = prompt.rows();
    int past = rows;
    try (var codes = graphs.loop == null ? new StepPredictor() : new LoopPredictor();
         var input = Tensors.of(graphs.env, next, 1, 1, HIDDEN);
         var pos = Tensors.of(graphs.env, positions, 3, 1, 1);
         var frameTensor = Tensors.of(graphs.env, frameCodes, 1, WIDTH)) {
      var residualFeeds = Map.of(graphs.residual.inputs[0], frameTensor);
      talker.feeds.put("inputs_embeds", input);
      talker.feeds.put("position_ids", pos);
      while (true) {
        var output = Tensors.readFloats((OnnxTensor) result.get(1));
        hidden.put(0, output, (rows - 1) * HIDDEN, HIDDEN);
        long[] frame = codes.predict(code);
        int index = frames.size();
        if (index % 25 == 0) {
          report.accept(index);
        }
        history[index] = code;
        frames.add(frame);
        frameCodes.put(0, frame);
        nextInput(residualFeeds, prompt.pad(), next);
        talker.advance();
        rows = 1;
        for (int i = 0; i < 3; i++) {
          positions.put(i, past);
        }
        mask.limit(++past);
        try (var attention = Tensors.of(graphs.env, mask, 1, past)) {
          talker.feeds.put("attention_mask", attention);
          result = talker.run(options);
        }
        // Even at the limit the final draw advances the noise for the next text chunk.
        code = draw(result, rows, history, frames.size(), eos);
        if (code == eos || frames.size() == history.length) {
          return frames.toArray(long[][]::new);
        }
      }
    }
  }

  private void nextInput(Map<String, OnnxTensor> feeds, float[] pad, FloatBuffer next)
      throws OrtException {
    try (var result = graphs.residual.run(feeds, options)) {
      var out = Tensors.readFloats((OnnxTensor) result.get(0));
      for (int i = 0; i < HIDDEN; i++) {
        next.put(i, out.get(i) + pad[i]);
      }
    }
  }

  private interface Predictor extends AutoCloseable {
    long[] predict(int code) throws OrtException;

    @Override
    void close();
  }

  private final class LoopPredictor implements Predictor {
    private final FloatBuffer gumbel = Tensors.floats(GROUPS * RESIDUAL_VOCAB);
    private final LongBuffer firstCode = Tensors.longs(1);
    private final List<OnnxTensor> tensors = new ArrayList<>();
    private final Map<String, OnnxTensor> feeds;

    LoopPredictor() throws OrtException {
      try {
        feeds = Map.of("talker_hidden", own(Tensors.of(graphs.env, hidden, 1, HIDDEN)),
            "code0", own(Tensors.of(graphs.env, firstCode, 1)),
            "noise", own(Tensors.of(graphs.env, gumbel, GROUPS, RESIDUAL_VOCAB)),
            "temperature", own(Tensors.of(graphs.env, new float[] {(float) TEMPERATURE}, 1)),
            "top_k", own(Tensors.of(graphs.env, new long[] {TOP_K}, 1)),
            "top_p", own(Tensors.of(graphs.env, new float[] {1}, 1)));
      } catch (OrtException | RuntimeException | Error failure) {
        close();
        throw failure;
      }
    }

    private OnnxTensor own(OnnxTensor tensor) {
      tensors.add(tensor);
      return tensor;
    }

    @Override
    public long[] predict(int code) throws OrtException {
      firstCode.put(0, code);
      QwenSampling.gumbel(gumbel, noise);
      try (var result = graphs.loop.run(feeds, options)) {
        return QwenGraphs.longs(Tensors.readLongs(QwenGraphs.tensor(result, "codes")));
      }
    }

    @Override
    public void close() {
      for (var tensor : tensors) {
        tensor.close();
      }
    }
  }

  private final class StepPredictor implements Predictor {
    private final FloatBuffer firstGroup = Tensors.floats(2 * HIDDEN);
    private final FloatBuffer groupRow = Tensors.floats(HIDDEN);
    private final LongBuffer firstCode = Tensors.longs(1);
    private final LongBuffer groupCode = Tensors.longs(1);
    private final LongBuffer groupIndex = Tensors.longs(1);
    private final QwenKv kv;
    private final List<OnnxTensor> tensors = new ArrayList<>();
    private final OnnxTensor firstInput, groupInput;
    private final Map<String, OnnxTensor> codecFeeds, groupFeeds;

    StepPredictor() throws OrtException {
      kv = new QwenKv(graphs, graphs.step, 2, 1);
      try {
        firstInput = own(Tensors.of(graphs.env, firstGroup, 1, 2, HIDDEN));
        groupInput = own(Tensors.of(graphs.env, groupRow, 1, 1, HIDDEN));
        var head = own(Tensors.of(graphs.env, groupIndex, 1));
        kv.feeds.put("head", head);
        codecFeeds = Map.of(graphs.codec.inputs[0], own(Tensors.of(graphs.env, firstCode, 1, 1)));
        groupFeeds = Map.of("codes", own(Tensors.of(graphs.env, groupCode, 1)), "group", head);
      } catch (OrtException | RuntimeException | Error failure) {
        close();
        throw failure;
      }
    }

    private OnnxTensor own(OnnxTensor tensor) {
      tensors.add(tensor);
      return tensor;
    }

    @Override
    public long[] predict(int code) throws OrtException {
      long[] codes = new long[WIDTH];
      codes[0] = code;
      firstCode.put(0, code);
      firstGroup.put(0, hidden, 0, HIDDEN);
      try (var result = graphs.codec.run(codecFeeds, options)) {
        firstGroup.put(HIDDEN, Tensors.readFloats((OnnxTensor) result.get(0)), 0, HIDDEN);
      }
      kv.reset();
      for (int j = 1; j <= GROUPS; j++) {
        groupIndex.put(0, j - 1);
        kv.feeds.put("inputs_embeds", j == 1 ? firstInput : groupInput);
        var result = kv.run(options);
        codes[j] = sampling.group(Tensors.readFloats((OnnxTensor) result.get(0)), noise);
        if (j < GROUPS) {
          groupCode.put(0, codes[j]);
          try (var embedded = graphs.group.run(groupFeeds, options)) {
            groupRow.put(0, Tensors.readFloats((OnnxTensor) embedded.get(0)), 0, HIDDEN);
          }
          kv.advance();
        }
      }
      return codes;
    }

    @Override
    public void close() {
      try {
        kv.close();
      } finally {
        for (var tensor : tensors) {
          tensor.close();
        }
      }
    }
  }
}
