package com.blockether.vis.inference.vibevoice;

import ai.djl.huggingface.tokenizers.HuggingFaceTokenizer;
import ai.djl.huggingface.tokenizers.jni.TokenizersLibrary;
import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OnnxTensorLike;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import charred.CanonicalStrings;
import charred.CharReader;
import charred.JSONReader;
import java.io.File;
import java.nio.file.Files;
import java.util.Map;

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
    TokenizersLibrary library = TokenizersLibrary.LIB;
    long encoding = library.encode(tokenizer.getHandle(), text, false);
    try {
      return library.getTokenIds(encoding);
    } finally {
      library.deleteEncoding(encoding);
    }
  }

  /** Run a session with optional cancellation. The caller owns the result. */
  public static OrtSession.Result run(OrtSession session,
      Map<String, ? extends OnnxTensorLike> inputs, OrtSession.RunOptions options)
      throws OrtException {
    return options == null ? session.run(inputs) : session.run(inputs, options);
  }

  /** Get a borrowed output tensor. It stays valid until the result closes. */
  public static OnnxTensor output(OrtSession.Result result, String name) {
    return (OnnxTensor) result.get(name).orElseThrow();
  }

  /** Copy the values of a float output into a Java array. */
  public static float[] floats(OnnxTensor tensor) {
    var buffer = tensor.getFloatBuffer();
    float[] data = new float[buffer.remaining()];
    buffer.get(data);
    return data;
  }

  /** Return the shape of the tensor. */
  public static long[] shape(OnnxTensor tensor) {
    return tensor.getInfo().getShape();
  }
}
