package com.blockether.vis.inference.qwen;

import java.nio.FloatBuffer;
import java.util.Arrays;

/** Samples Qwen's codec tokens using the same noise sequence as the speech engine. */
public final class QwenSampling {
  static final int VOCAB = 3072;
  static final int RESIDUAL_VOCAB = 2048;
  static final double TEMPERATURE = 0.9;
  static final int TOP_K = 50;
  private static final double PENALTY = 1.05;
  private static final int WINDOW = 64;

  private final double[] values = new double[VOCAB];
  private final double[] sorted = new double[VOCAB];
  private final double[] weights = new double[VOCAB];
  private final boolean[] repeated = new boolean[VOCAB];

  /** Draw the first code of a frame from one row of the talker logits. */
  public static int first(float[] logits, int offset, int[] history, int eos, long[] noise) {
    return new QwenSampling().first(FloatBuffer.wrap(logits), offset, history, history.length,
        eos, noise);
  }

  int first(FloatBuffer logits, int offset, int[] history, int size, int eos, long[] noise) {
    for (int i = 0; i < VOCAB; i++) {
      values[i] = i >= RESIDUAL_VOCAB && i != eos ? Double.NEGATIVE_INFINITY
          : logits.get(offset + i);
    }
    Arrays.fill(repeated, false);
    for (int i = Math.max(0, size - WINDOW); i < size; i++) {
      int token = history[i];
      if (!repeated[token]) {
        double x = values[token];
        values[token] = x < 0.0 ? x * PENALTY : x / PENALTY;
        repeated[token] = true;
      }
    }
    return draw(VOCAB, noise);
  }

  int group(FloatBuffer logits, long[] noise) {
    int n = logits.remaining();
    for (int i = 0; i < n; i++) {
      values[i] = logits.get();
    }
    return draw(n, noise);
  }

  private int draw(int n, long[] noise) {
    System.arraycopy(values, 0, sorted, 0, n);
    Arrays.sort(sorted, 0, n);
    double threshold = sorted[n - TOP_K];
    double top = sorted[n - 1];
    double total = 0.0;
    for (int i = 0; i < n; i++) {
      double x = values[i];
      double w = x < threshold ? 0.0 : Math.exp((x - top) / TEMPERATURE);
      weights[i] = w;
      total += w;
    }
    double target = total * uniform(noise);
    double acc = 0.0;
    int kept = -1;
    for (int i = 0; i < n; i++) {
      double w = weights[i];
      acc += w;
      if (w > 0.0) {
        if (acc >= target) {
          return i;
        }
        kept = i;
      }
    }
    return kept;
  }

  static void gumbel(FloatBuffer out, long[] noise) {
    for (int i = 0; i < out.capacity(); i++) {
      double u = Math.min(1.0 - 1.0e-7, Math.max(1.0e-10, uniform(noise)));
      out.put(i, (float) -Math.log(-Math.log(u)));
    }
  }

  private static double uniform(long[] state) {
    long s = state[0] += 0x9e3779b97f4a7c15L;
    long z = (s ^ (s >>> 30)) * 0xbf58476d1ce4e5b9L;
    z = (z ^ (z >>> 27)) * 0x94d049bb133111ebL;
    return ((z ^ (z >>> 31)) >>> 11) * 0x1.0p-53;
  }
}
