package com.blockether.vis.inference.vibevoice;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtSession;
import java.util.Map;

/** Feed one decoder result into the next call without copying its cache tensors. */
final class KvCache {
  private final String[] past;
  private final String[] present;

  KvCache(int layers) {
    past = names("past", layers);
    present = names("present", layers);
  }

  private static String[] names(String prefix, int layers) {
    String[] names = new String[2 * layers];
    for (int i = 0; i < layers; i++) {
      names[2 * i] = prefix + "_key_" + i;
      names[2 * i + 1] = prefix + "_value_" + i;
    }
    return names;
  }

  void feed(Map<String, OnnxTensor> inputs, OrtSession.Result previous) {
    for (int i = 0; i < past.length; i++) {
      inputs.put(past[i], VoiceRuntime.output(previous, present[i]));
    }
  }

  void feedEmpty(Map<String, OnnxTensor> inputs, OnnxTensor empty) {
    for (String name : past) {
      inputs.put(name, empty);
    }
  }

  void feedVoice(Map<String, OnnxTensor> inputs, Map<String, OnnxTensor> voice, String prefix) {
    for (String name : past) {
      inputs.put(name, voice.get(prefix + "." + name));
    }
  }
}
