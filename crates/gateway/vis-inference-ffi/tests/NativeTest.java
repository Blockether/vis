import dev.vis.transcribe.VisTranscribe;
import java.io.BufferedReader;
import java.io.FileReader;
import java.io.DataInputStream;
import java.io.FileInputStream;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Arrays;

public class NativeTest {
    static void emit(String key, String result) {
        System.out.println(key + " " + result);
    }

    static void memory(String stage) throws Exception {
        try (BufferedReader in = new BufferedReader(new FileReader("/proc/self/status"))) {
            String line;
            while ((line = in.readLine()) != null) {
                if (line.startsWith("VmRSS:") || line.startsWith("VmHWM:") || line.startsWith("RssAnon:"))
                    emit("memory", stage + " " + line);
            }
        }
    }

    public static void main(String[] args) throws Exception {
        String dir = args[0];
        memory("start");
        try (VisTranscribe engine = new VisTranscribe()) {
            emit("missing", engine.open(dir));
            emit("corrupt", engine.open(dir + "/bad"));
            emit("status", VisTranscribe.status(dir + "/models"));
            emit("open", engine.open(dir + "/models"));
            memory("loaded");
            emit("pcm16", engine.wav(dir + "/pl16.wav", "pl", "clean", null));
            emit("auto", engine.wav(dir + "/pl.wav", "auto", "verbatim", null));
            emit("pl", engine.wav(dir + "/pl.wav", "pl", "clean", null));
            try (DataInputStream wav = new DataInputStream(new FileInputStream(dir + "/pl.wav"))) {
                wav.skipBytes(44);
                byte[] audio = new byte[wav.available()];
                wav.readFully(audio);
                float[] samples = new float[audio.length / 4];
                ByteBuffer.wrap(audio).order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer().get(samples);
                emit("pcm", engine.pcm(samples, "pl", "clean", null));
                emit("live_start", engine.startLive("pl", "clean", 1500));
                emit("live_busy", engine.pcm(samples, "pl", "clean", null));
                float[] spoken = Arrays.copyOf(samples, samples.length + 32000);
                for (int start = 0; start < spoken.length; start += 1600) {
                    int end = Math.min(start + 1600, spoken.length);
                    emit("live", engine.feedLive(Arrays.copyOfRange(spoken, start, end)));
                }
                emit("live_result", engine.finishLive());
                emit("live_closed", engine.feedLive(new float[16000]));
            }
            emit("cancel", engine.wav(dir + "/long.wav", "pl", "clean", percent -> {
                emit("cancel_progress", Integer.toString(percent));
                if (percent > 20) {
                    Thread cancel = new Thread(engine::cancel);
                    cancel.start();
                    try { cancel.join(); }
                    catch (InterruptedException e) { throw new AssertionError(e); }
                }
            }));
            emit("tak", engine.wav(dir + "/tak.wav", "pl", "verbatim", null));
            emit("silence", engine.pcm(new float[16000], "auto", "clean", null));
            emit("long", engine.wav(dir + "/long.wav", "pl", "verbatim",
                    percent -> emit("progress", Integer.toString(percent))));
            memory("decoded");
        }
        memory("closed");
    }
}
