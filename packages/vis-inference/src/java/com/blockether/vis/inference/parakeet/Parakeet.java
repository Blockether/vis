package com.blockether.vis.inference.parakeet;

import com.k2fsa.sherpa.onnx.OfflineModelConfig;
import com.k2fsa.sherpa.onnx.OfflineRecognizer;
import com.k2fsa.sherpa.onnx.OfflineRecognizerConfig;
import com.k2fsa.sherpa.onnx.OfflineRecognizerResult;
import com.k2fsa.sherpa.onnx.OfflineStream;
import com.k2fsa.sherpa.onnx.OfflineTransducerModelConfig;
import com.k2fsa.sherpa.onnx.WaveReader;
import java.util.Arrays;

/** Loads the Parakeet model and decodes speech with sherpa-onnx. */
public final class Parakeet {
  private Parakeet() {}

  /** The samples of a validated WAV file. */
  public static final class Audio {
    private final float[] samples;
    private final int sampleRate;

    private Audio(float[] samples, int sampleRate) {
      this.samples = samples;
      this.sampleRate = sampleRate;
    }

    /** Returns the number of samples in the recording. */
    public int sampleCount() {
      return samples.length;
    }

    /** Returns the number of samples per second. */
    public int sampleRate() {
      return sampleRate;
    }
  }

  /** The decoded text and the times of tokens relative to the chunk. */
  public record Chunk(String text, String[] tokens, float[] timestamps, float[] durations) {}

  /** Opens the model files. The caller owns the recognizer. */
  public static OfflineRecognizer open(String encoder, String decoder, String joiner, String tokens) {
    var transducer = OfflineTransducerModelConfig.builder()
        .setEncoder(encoder).setDecoder(decoder).setJoiner(joiner).build();
    // A full CPU count in each of the three session pools slows decoding.
    var model = OfflineModelConfig.builder()
        .setTransducer(transducer).setTokens(tokens)
        .setNumThreads(Math.min(4, Runtime.getRuntime().availableProcessors()))
        .setDebug(false).setModelType("nemo_transducer").build();
    var config = OfflineRecognizerConfig.builder()
        .setOfflineModelConfig(model).setDecodingMethod("greedy_search").build();
    return new OfflineRecognizer(config);
  }

  /** Reads PCM samples. Validate the WAV structure before this call. */
  public static Audio readWav(String path) {
    var wav = new WaveReader(path);
    return new Audio(wav.getSamples(), wav.getSampleRate());
  }

  /** Decodes one nonempty range of samples in a new stream. */
  public static Chunk decode(OfflineRecognizer recognizer, Audio audio, int start, int end) {
    OfflineStream stream = recognizer.createStream();
    try {
      float[] samples = start == 0 && end == audio.samples.length
          ? audio.samples : Arrays.copyOfRange(audio.samples, start, end);
      stream.acceptWaveform(samples, audio.sampleRate);
      recognizer.decode(stream);
      OfflineRecognizerResult result = recognizer.getResult(stream);
      return new Chunk(
          result.getText(), result.getTokens(), result.getTimestamps(), result.getDurations());
    } finally {
      stream.release();
    }
  }
}
