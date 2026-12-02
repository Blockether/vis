package com.blockether.vis.inference.decisions;

import ai.djl.huggingface.tokenizers.HuggingFaceTokenizer;
import com.blockether.vis.inference.TokenIds;
import java.util.HashMap;
import java.util.Map;

/** Encode prompt fragments without asking for offsets or other unused tokenizer outputs. */
public final class DecisionTokens {
  private DecisionTokens() {}

  /** Return the token IDs and release the native encoding on exit. */
  public static long[] encode(HuggingFaceTokenizer tokenizer, String text) {
    return TokenIds.encode(tokenizer, text);
  }

  /** Reuse fragments within one request to a deterministic tokenizer. */
  public static final class Fragments {
    private final Map<String, long[]> values = new HashMap<>();
    private final HuggingFaceTokenizer tokenizer;

    /** Start a cache for one use of a deterministic tokenizer. */
    public Fragments(HuggingFaceTokenizer tokenizer) {
      this.tokenizer = tokenizer;
    }

    /** Get the token IDs for one fragment, or encode it once. */
    public long[] get(String text) {
      return values.computeIfAbsent(text, key -> encode(tokenizer, key));
    }
  }
}
