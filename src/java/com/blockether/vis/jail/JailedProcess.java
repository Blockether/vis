package com.blockether.vis.jail;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;

/** A {@link Process} backed by libvisjail descriptors and a native process reference. */
public final class JailedProcess extends Process {
  private static final int SIGTERM = 15;
  private static final int SIGKILL = 9;
  private static final int PTY_POLL_MIN_MS = 10;
  private static final int PTY_POLL_MAX_MS = 100;
  private final int process;
  private final long pid;
  private final boolean normalTermination;
  private final NativeOutputStream stdin;
  private final InputStream stdout;
  private final InputStream stderr;
  private final CompletableFuture<Integer> exit = new CompletableFuture<>();
  private final AtomicBoolean masterOpen;
  JailedProcess(int process, int input, int output, int error, boolean pty,
      long pid, boolean normalTermination) {
    this.process = process;
    this.pid = pid;
    this.normalTermination = normalTermination;
    if (pty) {
      masterOpen = new AtomicBoolean(true);
      stdin = new NativeOutputStream(input, masterOpen, false);
      java.io.PipedInputStream pipe;
      try {
        pipe = new java.io.PipedInputStream(64 * 1024);
        java.io.PipedOutputStream sink = new java.io.PipedOutputStream(pipe);
        stdout = pipe;
        stderr = InputStream.nullInputStream();
        startPtyReader(output, sink);
      } catch (IOException exception) {
        Jail.close(input);
        throw new JailException("Could not create process output pipe",
            Map.of("pid", pid), exception);
      }
    } else {
      masterOpen = null;
      stdin = new NativeOutputStream(input, new AtomicBoolean(true), true);
      stdout = new NativeInputStream(output);
      stderr = error < 0 ? InputStream.nullInputStream() : new NativeInputStream(error);
    }
    Thread.ofPlatform().daemon().name("visjail-reap-" + pid).start(this::reap);
  }

  private void reap() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment code = arena.allocate(Integer.BYTES);
      int status = Jail.waitFor(process, false, code);
      if (status == 1) {
        exit.complete(code.get(ValueLayout.JAVA_INT, 0));
      } else {
        exit.completeExceptionally(new IOException("native process wait failed: " + status));
      }
    } catch (Throwable throwable) {
      exit.completeExceptionally(throwable);
    } finally {
      // Like java.lang.Process: an owner that closes no stream keeps no descriptor of an
      // exited child. The output streams close themselves at their end.
      stdin.close();
    }
  }

  private void startPtyReader(int fd, java.io.PipedOutputStream sink) {
    Thread.ofPlatform().daemon().name("visjail-pty-read-" + pid).start(() -> {
      byte[] buffer = new byte[8192];
      // An idle shell polls less often: 10 ms after output, up to 100 ms when quiet.
      // The timeout only delays exit detection; output wakes the poll at once.
      int timeout = PTY_POLL_MIN_MS;
      try (sink) {
        while (true) {
          int ready = Jail.poll(fd, timeout);
          if (ready > 0) {
            timeout = PTY_POLL_MIN_MS;
            int count = Jail.read(fd, buffer);
            if (count <= 0) break;
            sink.write(buffer, 0, count);
            sink.flush();
          } else if (!exit.isDone()) {
            timeout = Math.min(PTY_POLL_MAX_MS, timeout * 2);
          } else {
            int count = Jail.read(fd, buffer);
            if (count <= 0) break;
            sink.write(buffer, 0, count);
          }
        }
      } catch (Throwable ignored) {
        // Closing the process or its consumer races the blocking native descriptor by design.
      } finally {
        if (masterOpen.compareAndSet(true, false)) Jail.close(fd);
      }
    });
  }

  @Override public OutputStream getOutputStream() { return stdin; }
  @Override public InputStream getInputStream() { return stdout; }
  @Override public InputStream getErrorStream() { return stderr; }

  @Override
  public int waitFor() throws InterruptedException {
    try {
      return exit.get();
    } catch (java.util.concurrent.ExecutionException exception) {
      throw failure(exception.getCause());
    }
  }

  @Override
  public boolean waitFor(long timeout, TimeUnit unit) throws InterruptedException {
    try {
      exit.get(timeout, unit);
      return true;
    } catch (TimeoutException exception) {
      return false;
    } catch (java.util.concurrent.ExecutionException exception) {
      throw failure(exception.getCause());
    }
  }

  @Override
  public int exitValue() {
    if (!exit.isDone()) throw new IllegalThreadStateException("process has not exited");
    try {
      return exit.join();
    } catch (java.util.concurrent.CompletionException exception) {
      throw failure(exception.getCause());
    }
  }

  @Override
  public CompletableFuture<Process> onExit() {
    // Observe the native reaper without blocking the common pool.
    return exit.thenApply(code -> this);
  }

  @Override public boolean isAlive() { return !exit.isDone(); }
  @Override public long pid() { return pid; }
  @Override public ProcessHandle toHandle() {
    return ProcessHandle.of(pid).orElseThrow(() -> new IllegalStateException("no process " + pid));
  }
  @Override public void destroy() { if (!exit.isDone()) Jail.kill(process, SIGTERM); }
  @Override public Process destroyForcibly() { if (!exit.isDone()) Jail.kill(process, SIGKILL); return this; }
  @Override public boolean supportsNormalTermination() { return normalTermination; }

  private static RuntimeException failure(Throwable cause) {
    return new JailException("Confined process wait failed: " + cause,
        Map.of(), cause);
  }

  private static final class NativeInputStream extends InputStream {
    private final int fd;
    private final AtomicBoolean open = new AtomicBoolean(true);
    // A close from another thread and the end of the stream both release the descriptor.
    // A number that a read still uses must not go back to the system, where a new file
    // can take it.
    private int readers;
    private boolean closing;
    private boolean ended;
    // Like java.lang.Process: a read after the owner's close fails, also after the end.
    private boolean closed;
    NativeInputStream(int fd) { this.fd = fd; }
    @Override public int read() throws IOException {
      byte[] one = new byte[1];
      int count = read(one, 0, 1);
      return count < 0 ? -1 : one[0] & 0xff;
    }
    @Override public int read(byte[] bytes, int offset, int length) throws IOException {
      synchronized (this) {
        if (closed) throw new IOException("stream is closed");
        if (ended) return -1;
        if (length == 0) return 0;
        readers++;
      }
      boolean end = false;
      try {
        byte[] buffer = offset == 0 && length == bytes.length ? bytes : new byte[length];
        int count = Jail.read(fd, buffer);
        if (count < 0) throw new IOException("native read failed: " + count);
        if (count == 0) {
          // Every writer is gone, so the readers are the last users of the descriptor.
          end = true;
          return -1;
        }
        if (buffer != bytes) System.arraycopy(buffer, 0, bytes, offset, count);
        return count;
      } finally {
        synchronized (this) {
          if (end) {
            ended = true;
            closing = true;
          }
          readers--;
          if (closing && readers == 0) release();
        }
      }
    }
    @Override public synchronized void close() {
      closed = true;
      closing = true;
      if (readers == 0) release();
    }
    private void release() {
      if (open.compareAndSet(true, false)) Jail.close(fd);
    }
  }

  private static final class NativeOutputStream extends OutputStream {
    private final int fd;
    private final AtomicBoolean open;
    private final boolean closes;
    // The process exit closes this stream from another thread. A descriptor number that
    // a write still uses must not go back to the system, where a new file can take it.
    private int writers;
    private boolean closing;
    NativeOutputStream(int fd, AtomicBoolean open, boolean closes) {
      this.fd = fd; this.open = open; this.closes = closes;
    }
    @Override public void write(int value) throws IOException { write(new byte[] {(byte) value}); }
    @Override public void write(byte[] bytes, int offset, int length) throws IOException {
      synchronized (this) {
        if (closing || !open.get()) throw new IOException("stream is closed");
        writers++;
      }
      try {
        int at = 0;
        while (at < length) {
          int count = Jail.write(fd, bytes, offset + at, length - at);
          if (count <= 0) throw new IOException("native write failed: " + count);
          at += count;
        }
      } finally {
        synchronized (this) {
          writers--;
          if (closing && writers == 0) release();
        }
      }
    }
    @Override public synchronized void close() {
      if (!closes) return;
      closing = true;
      if (writers == 0) release();
    }
    private void release() {
      if (open.compareAndSet(true, false)) Jail.close(fd);
    }
  }
}
