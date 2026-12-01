package com.blockether.vis.inference.qwen;

import static com.blockether.vis.inference.qwen.QwenSampling.RESIDUAL_VOCAB;
import static com.blockether.vis.inference.qwen.QwenSampling.TEMPERATURE;
import static com.blockether.vis.inference.qwen.QwenSampling.TOP_K;
import static com.blockether.vis.inference.qwen.QwenSampling.VOCAB;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtException;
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
  private final FloatBuffer next = Tensors.floats(HIDDEN);
  private final FloatBuffer gumbel;
  private final FloatBuffer firstGroup;
  private final FloatBuffer groupRow;

  private QwenGenerator(QwenGraphs graphs, long[] noise, RunOptions options) {
    this.graphs = graphs;
    this.noise = noise;
    this.options = options;
    gumbel = graphs.loop == null ? null : Tensors.floats(GROUPS * RESIDUAL_VOCAB);
    firstGroup = graphs.step == null ? null : Tensors.floats(2 * HIDDEN);
    groupRow = graphs.step == null ? null : Tensors.floats(HIDDEN);
  }

  /** Make up to {@code limit} frames from the prompt. The noise state advances in place. */
  public static long[][] generate(QwenGraphs graphs, QwenPrompt.Prefill prompt,
      int eos, int limit, long[] noise, IntConsumer report, RunOptions options) throws OrtException {
    return new QwenGenerator(graphs, noise, options).generate(prompt, eos, limit, report);
  }

  private long[][] generate(QwenPrompt.Prefill prompt, int eos, int limit, IntConsumer report)
      throws OrtException {
    var frames = new ArrayList<long[]>();
    var history = new int[limit];
    int rows = prompt.rows();
    int past = 0;
    var positions = Tensors.longs(3 * rows);
    var mask = Tensors.longs(rows + limit);
    for (int i = 0; i < mask.capacity(); i++) {
      mask.put(i, 1);
    }
    var embeds = Tensors.floats(prompt.embeds().length).put(prompt.embeds());
    try (var talker = new QwenKv(graphs, graphs.talker, 3, 2);
         var codes = graphs.loop == null ? new StepPredictor() : new LoopPredictor()) {
      while (true) {
        for (int i = 0; i < 3 * rows; i++) {
          positions.put(i, past + i % rows);
        }
        positions.limit(3 * rows);
        mask.limit(past + rows);
        try (var x = Tensors.of(graphs.env, embeds, 1, rows, HIDDEN);
             var pos = Tensors.of(graphs.env, positions, 3, 1, rows);
             var attention = Tensors.of(graphs.env, mask, 1, past + rows)) {
          talker.feeds.put("inputs_embeds", x);
          talker.feeds.put("position_ids", pos);
          talker.feeds.put("attention_mask", attention);
          var result = talker.run(options);
          var logits = ((OnnxTensor) result.get(0)).getFloatBuffer();
          int code = sampling.first(logits, (rows - 1) * VOCAB, history, frames.size(), eos, noise);
          // Even at the limit the final draw advances the noise for the next text chunk.
          if (code == eos || frames.size() == limit) {
            return frames.toArray(long[][]::new);
          }
          var output = ((OnnxTensor) result.get(1)).getFloatBuffer();
          hidden.put(0, output, (rows - 1) * HIDDEN, HIDDEN);
          long[] frame = codes.predict(code);
          int index = frames.size();
          if (index % 25 == 0) {
            report.accept(index);
          }
          history[index] = code;
          frames.add(frame);
          nextInput(frame, prompt.pad());
          talker.advance();
        }
        embeds = next;
        past += rows;
        rows = 1;
      }
    }
  }

  private void nextInput(long[] codes, float[] pad) throws OrtException {
    try (var input = Tensors.of(graphs.env, codes, 1, WIDTH);
         var result = graphs.residual.run(Map.of(graphs.residual.inputs[0], input), options)) {
      var out = ((OnnxTensor) result.get(0)).getFloatBuffer();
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
        return QwenGraphs.longs(QwenGraphs.tensor(result, "codes").getLongBuffer());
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
    private final QwenKv kv;

    StepPredictor() throws OrtException {
      kv = new QwenKv(graphs, graphs.step, 2, 1);
    }

    @Override
    public long[] predict(int code) throws OrtException {
      long[] codes = new long[WIDTH];
      codes[0] = code;
      firstGroup.put(0, hidden, 0, HIDDEN);
      try (var c = Tensors.of(graphs.env, new long[] {code}, 1, 1);
           var result = graphs.codec.run(Map.of(graphs.codec.inputs[0], c), options)) {
        firstGroup.put(HIDDEN, ((OnnxTensor) result.get(0)).getFloatBuffer(), 0, HIDDEN);
      }
      kv.reset();
      for (int j = 1; j <= GROUPS; j++) {
        int group = j - 1;
        try (var x = Tensors.of(graphs.env, j == 1 ? firstGroup : groupRow,
                 1, j == 1 ? 2 : 1, HIDDEN);
             var head = Tensors.of(graphs.env, new long[] {group}, 1)) {
          kv.feeds.put("inputs_embeds", x);
          kv.feeds.put("head", head);
          var result = kv.run(options);
          codes[j] = sampling.group(((OnnxTensor) result.get(0)).getFloatBuffer(), noise);
        }
        if (j < GROUPS) {
          try (var c = Tensors.of(graphs.env, new long[] {codes[j]}, 1);
               var g = Tensors.of(graphs.env, new long[] {group}, 1);
               var result = graphs.group.run(Map.of("codes", c, "group", g), options)) {
            groupRow.put(0, ((OnnxTensor) result.get(0)).getFloatBuffer(), 0, HIDDEN);
          }
          kv.advance();
        }
      }
      return codes;
    }

    @Override
    public void close() {
      kv.close();
    }
  }
}
