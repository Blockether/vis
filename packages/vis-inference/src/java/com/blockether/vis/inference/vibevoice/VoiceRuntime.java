package com.blockether.vis.inference.vibevoice;

import ai.djl.huggingface.tokenizers.HuggingFaceTokenizer;
import ai.onnxruntime.OnnxJavaType;
import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import ai.onnxruntime.TensorInfo;
import charred.CanonicalStrings;
import charred.CharReader;
import charred.JSONReader;
import com.blockether.vis.inference.InferenceMetrics;
import com.blockether.vis.inference.Tensors;
import com.blockether.vis.inference.TokenIds;
import java.io.File;
import java.nio.file.Files;
import java.util.Arrays;

/** Tensor, tokenizer and model file operations shared by the speech models. */
public final class VoiceRuntime {
  private VoiceRuntime() {}

  /** Read model metadata into persistent Clojure values. */
  @SuppressWarnings("try")
  public static Object readJson(File file) throws Exception {
    try (JSONReader reader = new JSONReader(null, JSONReader.immutableArrayReader,
        JSONReader.immutableObjReader, null, new CanonicalStrings())) {
      reader.beginParse(new CharReader(Files.readString(file.toPath())));
      return reader.readObject();
    }
  }

  /** Open an ONNX session with idle spinning disabled. Zero uses the ORT thread default. */
  public static OrtSession openSession(OrtEnvironment env, File file, int threads)
      throws OrtException {
    try (OrtSession.SessionOptions options = new OrtSession.SessionOptions()) {
      options.addConfigEntry("session.intra_op.allow_spinning", "0");
      if (threads > 0) {
        options.setIntraOpNumThreads(threads);
      }
      return env.createSession(file.getAbsolutePath(), options);
    }
  }

  /** Get token IDs without asking DJL to construct the character spans. */
  public static long[] tokenIds(HuggingFaceTokenizer tokenizer, String text) {
    return TokenIds.encode(tokenizer, text);
  }

  /** Decode IDs with the tokenizer's text cleanup rules. */
  public static String text(HuggingFaceTokenizer tokenizer, long[] tokens) {
    InferenceMetrics.tokenizerCall();
    return tokenizer.decode(tokens, true);
  }

  static boolean hasOutput(OrtSession session, String name, OnnxJavaType type, long... shape)
      throws OrtException {
    var info = session.getOutputInfo().get(name);
    return info != null && info.getInfo() instanceof TensorInfo tensor && tensor.type == type
        && Arrays.equals(tensor.getShape(), shape);
  }

  /** Get a borrowed output tensor. It stays valid until the result closes. */
  public static OnnxTensor output(OrtSession.Result result, String name) {
    return (OnnxTensor) result.get(name).orElseThrow();
  }

  /** Copy the values of a float output into a Java array. */
  public static float[] floats(OnnxTensor tensor) {
    var buffer = Tensors.readFloats(tensor);
    float[] data = new float[buffer.remaining()];
    buffer.get(data);
    return data;
  }

  /** Return the shape of the tensor. */
  public static long[] shape(OnnxTensor tensor) {
    return tensor.getInfo().getShape();
  }
}
