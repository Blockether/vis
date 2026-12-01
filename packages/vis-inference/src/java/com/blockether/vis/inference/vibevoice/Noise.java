package com.blockether.vis.inference.vibevoice;

import java.nio.FloatBuffer;

/** Portable SplitMix64 and Box-Muller noise for the speech models. */
public final class Noise {
  private Noise() {}

  /** A mutable, request-local noise state. */
  public static long[] state(long seed) {
    return new long[] {seed};
  }

  /** Draw a uniform value on [0, 1). */
  public static double uniform(long[] state) {
    long z = (state[0] += 0x9E3779B97F4A7C15L);
    z = (z ^ (z >>> 30)) * 0xBF58476D1CE4E5B9L;
    z = (z ^ (z >>> 27)) * 0x94D049BB133111EBL;
    return ((z ^ (z >>> 31)) >>> 11) * 0x1.0p-53;
  }

  private static double radius(long[] state) {
    return Math.sqrt(-2.0 * Math.log(1.0 - uniform(state)));
  }

  private static double angle(long[] state) {
    return 2.0 * Math.PI * uniform(state);
  }

  /** Draw one value and discard the second value of its pair. */
  static float gaussian(long[] state) {
    return (float) (radius(state) * Math.cos(angle(state)));
  }

  /** Return {@code n} standard normal values. For odd {@code n}, discard the last sine. */
  public static float[] gaussian(long[] state, int n) {
    var values = new float[n];
    fill(state, FloatBuffer.wrap(values));
    return values;
  }

  /** Fill a buffer from its start without changing its position. */
  static void fill(long[] state, FloatBuffer values) {
    for (int i = 0; i < values.limit(); i += 2) {
      double radius = radius(state);
      double angle = angle(state);
      values.put(i, (float) (radius * Math.cos(angle)));
      if (i + 1 < values.limit()) {
        values.put(i + 1, (float) (radius * Math.sin(angle)));
      }
    }
  }
}
