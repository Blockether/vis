package com.blockether.vis.inference.qwen;

import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import ai.onnxruntime.OrtSession.Result;
import ai.onnxruntime.OrtSession.RunOptions;
import ai.onnxruntime.OrtSession.SessionOptions;
import charred.CharReader;
import charred.JSONReader;
import clojure.lang.IPersistentMap;
import com.blockether.vis.inference.Tensors;
import java.nio.FloatBuffer;
import java.nio.LongBuffer;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Owns the graphs of one Qwen speaker or clone bundle. */
public final class QwenGraphs implements AutoCloseable {
  static final class Graph {
    final OrtSession session;
    final String[] inputs;

    Graph(OrtSession session) {
      this.session = session;
      inputs = session.getInputNames().toArray(String[]::new);
    }

    Result run(Map<String, OnnxTensor> feeds, RunOptions options) throws OrtException {
      return Tensors.run(session, feeds, options);
    }

    float[] read(OnnxTensor input, RunOptions options) throws OrtException {
      try (var result = run(Map.of(inputs[0], input), options)) {
        return floats(result, 0);
      }
    }
  }

  final OrtEnvironment env;
  final Graph text, codec, talker, residual, decoder;
  final Graph loop, step, group, speaker, encoder;
  private final List<OrtSession> sessions;
  private final IPersistentMap config;
  private final long modelBytes;

  /** Open the model graphs; the clone uses its own export and the shared decoder. */
  public static QwenGraphs open(OrtEnvironment env, Path dir, Path shared, Path export)
      throws Exception {
    var sessions = new ArrayList<OrtSession>();
    try {
      return new QwenGraphs(env, dir, shared, export, sessions);
    } catch (Exception | Error failure) {
      close(sessions, failure);
      throw failure;
    }
  }

  private QwenGraphs(OrtEnvironment env, Path dir, Path shared, Path export,
      List<OrtSession> sessions) throws Exception {
    this.env = env;
    this.sessions = sessions;
    config = readConfig(dir.resolve("config.json"));
    var exported = export == null ? dir : export;
    var files = new ArrayList<Path>();
    talker = openGraph(exported, "talker_cache.onnx", files);
    text = openGraph(exported, "text_embed.onnx", files);
    codec = openGraph(dir, "codec_embed.onnx", files);
    residual = openGraph(dir, "residual_embed.onnx", files);
    decoder = openGraph(shared, "tok_decoder.onnx", files);
    if (export == null) {
      loop = openGraph(dir, "code_predictor_loop.onnx", files);
      step = group = speaker = encoder = null;
    } else {
      loop = null;
      step = openGraph(export, "code_predictor_step.onnx", files);
      group = openGraph(export, "code_predictor_embed.onnx", files);
      speaker = openGraph(dir, "speaker_encoder.onnx", files);
      encoder = openGraph(dir, "tok_encoder.onnx", files);
    }
    long bytes = 0;
    for (Path file : files) {
      bytes += Files.size(file);
    }
    modelBytes = bytes;
  }

  @SuppressWarnings("try")
  private static IPersistentMap readConfig(Path path) throws Exception {
    try (var reader = new JSONReader(null, null, null, null, null)) {
      reader.beginParse(new CharReader(Files.readString(path)));
      return (IPersistentMap) reader.readObject();
    }
  }

  private Graph openGraph(Path dir, String name, List<Path> files) throws OrtException {
    Path file = dir.resolve(name);
    try (var options = new SessionOptions()) {
      options.addConfigEntry("session.intra_op.allow_spinning", "0");
      var session = env.createSession(file.toAbsolutePath().toString(), options);
      sessions.add(session);
      files.add(file);
      return new Graph(session);
    }
  }

  /** The model configuration as persistent maps and vectors with string keys. */
  public IPersistentMap config() {
    return config;
  }

  /** The size of the graph files in this bundle, in bytes. */
  public long modelBytes() {
    return modelBytes;
  }

  /** The session handles for the speech model cache to close. */
  public List<OrtSession> sessions() {
    return List.copyOf(sessions);
  }

  static float[] floats(Result result, int index) {
    return floats(Tensors.readFloats((OnnxTensor) result.get(index)));
  }

  static float[] floats(FloatBuffer buffer) {
    var data = new float[buffer.remaining()];
    buffer.get(data);
    return data;
  }

  static OnnxTensor tensor(Result result, String name) {
    return (OnnxTensor) result.get(name).orElseThrow();
  }

  static long[] longs(LongBuffer buffer) {
    var data = new long[buffer.remaining()];
    buffer.get(data);
    return data;
  }

  private static Throwable close(List<OrtSession> sessions, Throwable failure) {
    for (int i = sessions.size() - 1; i >= 0; i--) {
      try {
        sessions.get(i).close();
      } catch (OrtException | RuntimeException e) {
        if (failure == null) {
          failure = e;
        } else {
          failure.addSuppressed(e);
        }
      }
    }
    sessions.clear();
    return failure;
  }

  @Override
  public void close() throws OrtException {
    switch (close(sessions, null)) {
      case null -> { }
      case OrtException e -> throw e;
      case RuntimeException e -> throw e;
      default -> throw new AssertionError("Unexpected close failure");
    }
  }
}
