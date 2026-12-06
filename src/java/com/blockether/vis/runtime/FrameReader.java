package com.blockether.vis.runtime;

import java.io.IOException;
import java.io.InputStream;
import java.util.Arrays;

/**
 * Reads newline-terminated frames from a runtime worker connection. It reads in chunks and keeps
 * the bytes after a newline for the next frame. One reader serves one connection and one thread.
 */
public final class FrameReader {
    /** The frame grew past the byte limit before its newline. */
    public static final class TooLargeException extends IOException {
        private static final long serialVersionUID = 1L;

        public TooLargeException() {
            super("The runtime frame exceeds the byte limit.");
        }
    }

    private static final int CHUNK = 8192;

    private final InputStream in;
    private final int limit;
    private final byte[] chunk = new byte[CHUNK];
    private int pos;
    private int end;

    public FrameReader(InputStream in, int limit) {
        this.in = in;
        this.limit = limit;
    }

    /**
     * Returns the next frame without its newline, or null when the stream ends first. Throws
     * TooLargeException when the frame has more than limit bytes.
     */
    public byte[] next() throws IOException {
        byte[] frame = null;
        int size = 0;
        while (true) {
            if (pos == end) {
                int n = in.read(chunk, 0, CHUNK);
                if (n < 0) {
                    return null;
                }
                pos = 0;
                end = n;
                continue;
            }
            int start = pos;
            int i = start;
            while (i < end && chunk[i] != '\n') {
                i++;
            }
            int n = i - start;
            if ((long) size + n > limit) {
                throw new TooLargeException();
            }
            boolean complete = i < end;
            pos = complete ? i + 1 : end;
            if (complete && frame == null) {
                return Arrays.copyOfRange(chunk, start, i);
            }
            if (frame == null) {
                frame = new byte[Math.min(limit, 4 * CHUNK)];
            }
            if (size + n > frame.length) {
                frame = Arrays.copyOf(frame, (int) Math.min(limit, Math.max((long) size + n, 2L * frame.length)));
            }
            System.arraycopy(chunk, start, frame, size, n);
            size += n;
            if (complete) {
                return size == frame.length ? frame : Arrays.copyOf(frame, size);
            }
        }
    }
}
