package dev.vis.transcribe;

import java.nio.charset.StandardCharsets;
import java.util.Objects;

/** Blocking calls for a serial worker. cancel() can run on any thread. */
public final class VisTranscribe implements AutoCloseable {
    static { System.loadLibrary("vis_transcribe"); }

    public interface Progress { void report(int percent); }

    private long handle;
    private boolean running;

    private static byte[] utf8(String value) {
        if (value.indexOf(0) >= 0) throw new IllegalArgumentException("NUL in argument");
        return (value + '\0').getBytes(StandardCharsets.UTF_8);
    }

    private static String json(byte[] bytes) {
        return new String(bytes, StandardCharsets.UTF_8);
    }

    public static String status(String directory) {
        return json(models(utf8(directory), null));
    }

    public synchronized String open(String directory) {
        if (handle != 0) throw new IllegalStateException("Already open");
        long[] out = new long[1];
        byte[] response = models(utf8(directory), out);
        handle = out[0];
        return json(response);
    }

    public String wav(String path, String language, String mode, Progress progress) {
        return run(utf8(path), null, language, mode, progress);
    }

    public String pcm(float[] samples, String language, String mode, Progress progress) {
        return run(null, Objects.requireNonNull(samples), language, mode, progress);
    }

    private String run(byte[] path, float[] samples, String language, String mode, Progress progress) {
        return call(() -> decode(handle, path, samples, utf8(language), utf8(mode), progress));
    }

    /** Opens a dictation. It ends itself after silenceMs without speech. 0 never ends it. */
    public String startLive(String language, String mode, int silenceMs) {
        if (silenceMs < 0) throw new IllegalArgumentException("Negative silence");
        return call(() -> start(handle, utf8(language), utf8(mode), silenceMs));
    }

    /** Give it all audio of the microphone, silence too. */
    public String feedLive(float[] samples) {
        return call(() -> feed(handle, Objects.requireNonNull(samples)));
    }

    public String finishLive() {
        return call(() -> finish(handle));
    }

    public synchronized void cancelLive() {
        if (running) throw new IllegalStateException("Busy");
        if (handle != 0) drop(handle);
    }

    private interface Call { byte[] run(); }

    private String call(Call call) {
        synchronized (this) {
            if (handle == 0 || running) throw new IllegalStateException("Closed or busy");
            running = true;
        }
        try {
            return json(call.run());
        } finally {
            synchronized (this) { running = false; }
        }
    }

    public synchronized void cancel() {
        if (running) interrupt(handle);
    }

    @Override public synchronized void close() {
        if (running) throw new IllegalStateException("Wait for transcription to return");
        if (handle != 0) release(handle);
        handle = 0;
    }

    private static native byte[] models(byte[] dir, long[] out);
    private static native byte[] decode(long handle, byte[] path, float[] samples,
                                        byte[] language, byte[] mode, Progress progress);
    private static native byte[] start(long handle, byte[] language, byte[] mode, int silenceMs);
    private static native byte[] feed(long handle, float[] samples);
    private static native byte[] finish(long handle);
    private static native void drop(long handle);
    private static native void interrupt(long handle);
    private static native void release(long handle);
}
