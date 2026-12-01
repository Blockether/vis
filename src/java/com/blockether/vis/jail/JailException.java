package com.blockether.vis.jail;

import java.util.Map;

/** A jail loading or execution failure with diagnostic fields. */
public final class JailException extends RuntimeException {

  private static final long serialVersionUID = 1L;

  private final transient Map<String, Object> data;

  /**
   * Create a failure with immutable diagnostic fields.
   * @param message human-readable explanation
   * @param data diagnostic fields; null becomes an empty map
   */
  public JailException(String message, Map<String, Object> data) {
    super(message);
    this.data = data == null ? Map.of() : Map.copyOf(data);
  }

  /**
   * Create a failure while preserving its underlying cause.
   * @param message human-readable explanation
   * @param data diagnostic fields; null becomes an empty map
   * @param cause underlying failure
   */
  public JailException(String message, Map<String, Object> data, Throwable cause) {
    super(message, cause);
    this.data = data == null ? Map.of() : Map.copyOf(data);
  }

  /** @return immutable diagnostic fields available for this failure */
  public Map<String, Object> data() {
    return data;
  }

  /**
   * Look up one diagnostic field without assuming that it exists.
   * @param key diagnostic field name
   * @return the field value, or null when absent
   */
  public Object get(String key) {
    return data.get(key);
  }
}
