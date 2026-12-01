package com.blockether.vis.inference.vibevoice;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import clojure.lang.IPersistentMap;
import clojure.lang.PersistentArrayMap;
import com.blockether.vis.inference.Tensors;
import java.io.File;
import java.io.IOException;
import java.io.RandomAccessFile;
import java.util.List;
import java.util.Map;

/** Read the bfloat16 prompt state for a VibeVoice speaker. */
public final class VoicePrompts {
  private VoicePrompts() {}

  /** Load a voice prompt as native tensors. The caller owns all returned tensors. */
  public static IPersistentMap load(OrtEnvironment env, File file, List<?> specs)
      throws IOException, OrtException {
    IPersistentMap tensors = PersistentArrayMap.EMPTY;
    try (var input = new RandomAccessFile(file, "r")) {
      for (var entry : specs) {
        var spec = (Map<?, ?>) entry;
        var name = (String) spec.get("name");
        var dimensions = (List<?>) spec.get("shape");
        var shape = new long[dimensions.size()];
        for (int i = 0; i < shape.length; i++) {
          shape[i] = ((Number) dimensions.get(i)).longValue();
        }
        int bytes = Math.toIntExact(((Number) spec.get("bytes")).longValue());
        var raw = new byte[bytes];
        input.seek(((Number) spec.get("offset")).longValue());
        input.readFully(raw);
        var values = Tensors.floats(bytes / 2);
        for (int i = 0; i < bytes / 2; i++) {
          int bits = Byte.toUnsignedInt(raw[2 * i]) | (Byte.toUnsignedInt(raw[2 * i + 1]) << 8);
          values.put(Float.intBitsToFloat(bits << 16));
        }
        tensors = tensors.assoc(name, Tensors.of(env, values, shape));
      }
      return tensors;
    } catch (IOException | OrtException | RuntimeException | Error failure) {
      for (var entry : (Iterable<?>) tensors) {
        var tensor = (OnnxTensor) ((Map.Entry<?, ?>) entry).getValue();
        try {
          tensor.close();
        } catch (RuntimeException | Error closeError) {
          failure.addSuppressed(closeError);
        }
      }
      throw failure;
    }
  }
}
