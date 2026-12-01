package com.blockether.vis.inference.decisions;

import charred.CanonicalStrings;
import charred.CharReader;
import charred.JSONReader;
import clojure.lang.PersistentArrayMap;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Read decision JSON into persistent values without changing the order of object keys. */
public final class DecisionJson {
  private DecisionJson() {}

  private static final JSONReader.ObjReader ORDERED = new JSONReader.ObjReader() {
    @Override public Object newObj() {
      return JSONReader.rawObjReader.newObj();
    }

    @Override public Object onKV(Object object, Object key, Object value) {
      return JSONReader.rawObjReader.onKV(object, key, value);
    }

    @Override public Object finalizeObj(Object object) {
      Object[] pairs = ((List<?>) object).toArray();
      if (pairs.length <= 32) {
        return PersistentArrayMap.createAsIfByAssoc(pairs);
      }
      // Keep the first position and the last value of each key.
      Map<Object, Integer> positions = HashMap.newHashMap(pairs.length / 2);
      int size = 0;
      for (int i = 0; i < pairs.length; i += 2) {
        Object key = pairs[i];
        Integer position = positions.putIfAbsent(key, size + 1);
        if (position == null) {
          pairs[size++] = key;
          pairs[size++] = pairs[i + 1];
        } else {
          pairs[position] = pairs[i + 1];
        }
      }
      return new PersistentArrayMap(size == pairs.length ? pairs : Arrays.copyOf(pairs, size));
    }
  };

  /** Read one JSON value. Object keys keep their input order, including in child objects. */
  @SuppressWarnings("try")
  public static Object read(String text) throws Exception {
    JSONReader parser = new JSONReader(null, null, ORDERED, null, new CanonicalStrings());
    try (CharReader input = new CharReader(text)) {
      parser.beginParse(input);
      return parser.readObject();
    }
  }

  /** Read UTF-8 model JSON, or return null if it is empty or not valid JSON. */
  public static Object readFile(Path file) throws java.io.IOException {
    String text = Files.readString(file);
    try {
      return read(text);
    } catch (Exception invalidJson) {
      return null;
    }
  }
}
