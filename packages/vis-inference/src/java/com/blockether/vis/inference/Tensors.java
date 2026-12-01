package com.blockether.vis.inference;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.FloatBuffer;
import java.nio.LongBuffer;

/**
 * Tensor construction shared by the model runners. A direct buffer in native order goes to
 * ONNX Runtime without a copy; a Java array or a heap buffer is copied once more.
 */
public final class Tensors {
  private Tensors() {}

  /** A direct native-order buffer for {@code n} longs, to fill and then pass to a tensor. */
  public static LongBuffer longs(int n) {
    return ByteBuffer.allocateDirect(Math.multiplyExact(n, Long.BYTES))
        .order(ByteOrder.nativeOrder())
        .asLongBuffer();
  }

  /** A direct native-order buffer for {@code n} floats, to fill and then pass to a tensor. */
  public static FloatBuffer floats(int n) {
    return ByteBuffer.allocateDirect(Math.multiplyExact(n, Float.BYTES))
        .order(ByteOrder.nativeOrder())
        .asFloatBuffer();
  }

  /** An INT64 tensor of {@code shape} over the values that {@code values} holds from 0. */
  public static OnnxTensor of(OrtEnvironment env, LongBuffer values, long... shape)
      throws OrtException {
    values.rewind();
    return OnnxTensor.createTensor(env, values, shape);
  }

  /** A FLOAT tensor of {@code shape} over the values that {@code values} holds from 0. */
  public static OnnxTensor of(OrtEnvironment env, FloatBuffer values, long... shape)
      throws OrtException {
    values.rewind();
    return OnnxTensor.createTensor(env, values, shape);
  }

  /** An INT64 tensor of {@code shape} with a copy of {@code values}. */
  public static OnnxTensor of(OrtEnvironment env, long[] values, long... shape)
      throws OrtException {
    return of(env, longs(values.length).put(values), shape);
  }

  /** A FLOAT tensor of {@code shape} with a copy of {@code values}. */
  public static OnnxTensor of(OrtEnvironment env, float[] values, long... shape)
      throws OrtException {
    return of(env, floats(values.length).put(values), shape);
  }
}
