package com.blockether.vis.inference;

import java.util.concurrent.atomic.LongAdder;

/** Counts calls made by the Java ONNX and tokenizer runners. */
public final class InferenceMetrics {
  private static final boolean ENABLED = Boolean.getBoolean("vis.inference.metrics");

  private InferenceMetrics() {}

  private static final class Counters {
    static final LongAdder RUNS = new LongAdder();
    static final LongAdder TENSORS = new LongAdder();
    static final LongAdder TOKENIZER = new LongAdder();
    static final LongAdder READS = new LongAdder();
  }

  /** A process-wide snapshot. Take two snapshots around one request to get its counts. */
  public record Snapshot(long sessionRuns, long tensorCreations, long tokenizerCalls,
                         long outputReads) {}

  public static Snapshot snapshot() {
    return ENABLED ? new Snapshot(Counters.RUNS.sum(), Counters.TENSORS.sum(),
        Counters.TOKENIZER.sum(), Counters.READS.sum()) : new Snapshot(0, 0, 0, 0);
  }

  public static void sessionRun() {
    if (ENABLED) {
      Counters.RUNS.increment();
    }
  }

  public static void tensorCreation() {
    if (ENABLED) {
      Counters.TENSORS.increment();
    }
  }

  public static void tokenizerCall() {
    if (ENABLED) {
      Counters.TOKENIZER.increment();
    }
  }

  public static void outputRead() {
    if (ENABLED) {
      Counters.READS.increment();
    }
  }
}
