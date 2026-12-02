package com.blockether.vis.inference.vibevoice;

/** Sample processing shared by the speech callers. */
public final class AudioSamples {
  private AudioSamples() {}

  /** Return true if the buffer contains no infinities or NaNs. */
  public static boolean allFinite(float[] samples) {
    for (float sample : samples) {
      if (!Float.isFinite(sample)) {
        return false;
      }
    }
    return true;
  }

  /** Resample with a Hann-windowed sinc and 16 zero crossings on each side. */
  public static float[] resample(float[] samples, long from, long to) {
    if (from == to) {
      return samples;
    }
    double ratio = (double) to / from;
    double cutoff = Math.min(1.0, ratio);
    double width = 16.0 / cutoff;
    var result = new float[Math.toIntExact((long) Math.floor(samples.length * ratio))];
    for (int i = 0; i < result.length; i++) {
      double t = i / ratio;
      int lo = (int) Math.max(0, Math.ceil(t - width));
      int hi = (int) Math.min(samples.length - 1, Math.floor(t + width));
      double sum = 0.0;
      for (int j = lo; j <= hi; j++) {
        double d = j - t;
        double x = cutoff * d;
        double sinc = x == 0.0 ? 1.0 : Math.sin(Math.PI * x) / (Math.PI * x);
        double w = 0.5 + 0.5 * Math.cos(Math.PI * d / width);
        sum += samples[j] * cutoff * sinc * w;
      }
      result[i] = (float) sum;
    }
    return result;
  }
}
