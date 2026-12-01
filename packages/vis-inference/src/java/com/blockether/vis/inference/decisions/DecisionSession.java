package com.blockether.vis.inference.decisions;

import ai.djl.huggingface.tokenizers.HuggingFaceTokenizer;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Map;

/** Own the tokenizer and ONNX session for one resident decision model. */
public record DecisionSession(OrtEnvironment environment, OrtSession session,
                              HuggingFaceTokenizer tokenizer) implements AutoCloseable {
  /** Open the verified bundle. Check raw lengths for causal models before truncation. */
  public static DecisionSession open(Path dir, int threads, boolean fullPrompt)
      throws IOException, OrtException {
    OrtEnvironment env = OrtEnvironment.getEnvironment();
    HuggingFaceTokenizer tokenizer = openTokenizer(dir, fullPrompt);
    try (OrtSession.SessionOptions options = new OrtSession.SessionOptions()) {
      options.setIntraOpNumThreads(threads);
      OrtSession session = env.createSession(dir.resolve("model.onnx").toAbsolutePath().toString(),
                                             options);
      return new DecisionSession(env, session, tokenizer);
    } catch (OrtException | RuntimeException | Error failure) {
      try {
        tokenizer.close();
      } catch (RuntimeException closeFailure) {
        failure.addSuppressed(closeFailure);
      }
      throw failure;
    }
  }

  /** Open the tokenizer for the bundle, with or without its default truncation limit. */
  public static HuggingFaceTokenizer openTokenizer(Path dir, boolean fullPrompt) throws IOException {
    Path file = dir.resolve("tokenizer/tokenizer.json");
    return fullPrompt ? HuggingFaceTokenizer.newInstance(file, Map.of("truncation", "false"))
                      : HuggingFaceTokenizer.newInstance(file);
  }

  @SuppressWarnings("try")
  @Override public void close() throws OrtException {
    try (HuggingFaceTokenizer ownedTokenizer = tokenizer; OrtSession ownedSession = session) {
      // Close the session before the tokenizer, even if the session cannot close.
    }
  }
}
