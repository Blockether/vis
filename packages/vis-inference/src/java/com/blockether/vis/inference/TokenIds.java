package com.blockether.vis.inference;

import ai.djl.huggingface.tokenizers.HuggingFaceTokenizer;
import ai.djl.huggingface.tokenizers.jni.TokenizersLibrary;

/** Read token IDs without asking for offsets or other unused tokenizer outputs. */
public final class TokenIds {
  private TokenIds() {}

  /** Encode one prompt and release the native encoding on exit. */
  public static long[] encode(HuggingFaceTokenizer tokenizer, String text) {
    TokenizersLibrary library = TokenizersLibrary.LIB;
    InferenceMetrics.tokenizerCall();
    long encoding = library.encode(tokenizer.getHandle(), text, false);
    try {
      InferenceMetrics.tokenizerCall();
      return library.getTokenIds(encoding);
    } finally {
      InferenceMetrics.tokenizerCall();
      library.deleteEncoding(encoding);
    }
  }

  /** Encode prompts in order; do not let one prompt change another prompt's padding. */
  public static long[][] batch(HuggingFaceTokenizer tokenizer, String[] prompts) {
    var ids = new long[prompts.length][];
    if (prompts.length < 2 || !"DO_NOT_PAD".equals(tokenizer.getPadding())) {
      for (int i = 0; i < prompts.length; i++) {
        ids[i] = encode(tokenizer, prompts[i]);
      }
      return ids;
    }
    TokenizersLibrary library = TokenizersLibrary.LIB;
    InferenceMetrics.tokenizerCall();
    long[] encodings = library.batchEncode(tokenizer.getHandle(), prompts, false);
    try {
      for (int i = 0; i < encodings.length; i++) {
        InferenceMetrics.tokenizerCall();
        ids[i] = library.getTokenIds(encodings[i]);
      }
    } finally {
      for (long encoding : encodings) {
        InferenceMetrics.tokenizerCall();
        library.deleteEncoding(encoding);
      }
    }
    return ids;
  }
}
