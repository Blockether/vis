package com.blockether.vis.jail;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/** FFM boundary for the process-local {@code libvisjail} launcher. */
public final class Jail {
  private static final int ERROR_CAPACITY = 4096;
  private static final int RESULT_COUNT = 4;
  private static final int PTY = 1;
  private static final int MERGE_STDERR = 2;
  private static final int CONFINED = 4;
  /** The complete FFM registration surface for libvisjail. */
  private static final Map<String, FunctionDescriptor> SIGNATURES = Map.of(
      "visjail_spawn", descriptor(ValueLayout.ADDRESS, ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
          ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS, ValueLayout.ADDRESS,
          ValueLayout.JAVA_INT),
      "visjail_read", descriptor(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
          ValueLayout.JAVA_INT),
      "visjail_write", descriptor(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
          ValueLayout.JAVA_INT),
      "visjail_close", descriptor(ValueLayout.JAVA_INT),
      "visjail_poll", descriptor(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
      "visjail_wait", descriptor(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS),
      "visjail_kill", descriptor(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));

  private static Map<String, MethodHandle> handles;

  /**
   * Symbols that only some platform libraries export, linked on first use. A native image
   * links only a declared descriptor, so each one is here and not made from its arguments.
   */
  private static final Map<String, FunctionDescriptor> OPTIONAL_SIGNATURES = Map.of(
      "visjail_end_confined", descriptor(ValueLayout.ADDRESS),
      "visjail_loopback_peer_confined", descriptor(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS, ValueLayout.ADDRESS));

  private static final Map<String, MethodHandle> optional = new HashMap<>();

  private Jail() {}

  private static FunctionDescriptor descriptor(MemoryLayout... arguments) {
    return FunctionDescriptor.of(ValueLayout.JAVA_INT, arguments);
  }

  static SymbolLookup libraryLookup() {
    return JailProvider.load().lookup;
  }

  /** Check that the staged provider is present and accepts this platform. */
  public static void verify() {
    JailProvider.load();
  }

  /** Refuse a policy that needs a field the provider does not advertise. */
  public static void requirePolicyFields(String... fields) {
    JailProvider.requireFields(fields);
  }

  private static synchronized Map<String, MethodHandle> handles() {
    if (handles == null) {
      Linker linker = Linker.nativeLinker();
      SymbolLookup lookup = libraryLookup();
      Map<String, MethodHandle> linked = new HashMap<>();
      for (Map.Entry<String, FunctionDescriptor> entry : SIGNATURES.entrySet()) {
        MemorySegment address = lookup.find(entry.getKey()).orElseThrow(() ->
            new JailException("Process-jail library exports no " + entry.getKey(),
                Map.of("symbol", entry.getKey())));
        linked.put(entry.getKey(), linker.downcallHandle(address, entry.getValue()));
      }
      handles = Map.copyOf(linked);
    }
    return handles;
  }

  private static byte[] blob(List<String> values) {
    int size = values.isEmpty() ? 1 : 0;
    List<byte[]> encoded = new ArrayList<>(values.size());
    for (String value : values) {
      if (value == null || value.indexOf('\0') >= 0) {
        throw new IllegalArgumentException("process strings must be non-null and contain no NUL");
      }
      byte[] bytes = value.getBytes(StandardCharsets.UTF_8);
      encoded.add(bytes);
      size += bytes.length + 1;
    }
    byte[] result = new byte[size];
    int at = 0;
    for (byte[] bytes : encoded) {
      System.arraycopy(bytes, 0, result, at, bytes.length);
      at += bytes.length + 1;
    }
    return result;
  }

  /** Set in a confined child's environment; Seatbelt is inherited across exec and refuses a second profile. */
  public static final String MARKER = "VIS_SEATBELT_ACTIVE";

  /** The Unix inheritance marker. Windows never treats an environment variable as confinement. */
  public static boolean inherited() {
    return !JailProvider.platform().startsWith("windows-") && "1".equals(System.getenv(MARKER));
  }

  private static boolean wsl1() {
    try {
      String release = Files.readString(Path.of("/proc/sys/kernel/osrelease")).toLowerCase(Locale.ROOT);
      return release.contains("microsoft") && !release.contains("wsl2");
    } catch (IOException | RuntimeException e) {
      return false;
    }
  }

  /** Why this host cannot confine a child, or null when it can. */
  public static String unsupportedReason() {
    String platform;
    try {
      platform = JailProvider.platform();
    } catch (JailException e) {
      return "the OS process jail is not available on this operating system";
    }
    if (platform.startsWith("windows-")) {
      return "path-based JailPolicy is not available on Windows; use WindowsJail's private workspace";
    }
    if (!platform.startsWith("darwin-") && !platform.startsWith("linux-")) {
      return "the OS process jail is not available on this operating system";
    }
    if (platform.startsWith("linux-") && wsl1()) {
      return "WSL1 has no real Linux kernel namespaces; the jail needs WSL2";
    }
    try {
      verify();
    } catch (JailException e) {
      return e.getMessage();
    }
    return null;
  }

  public static boolean supported() {
    return unsupportedReason() == null;
  }

  /**
   * Spawn a detached process, confined under {@code policy} when one is given: a
   * Seatbelt profile on macOS, embedded bubblewrap on Linux, compiled here from
   * the one policy value. A null policy applies no jail but keeps the process
   * group, PTY and stream handling. Inside a confined child the policy is
   * already the kernel's, so the child is spawned as it is, still marked. The
   * environment is complete, not host additions. Windows uses the separate
   * {@link WindowsJail} workspace contract; this method rejects it, even with a null policy.
   */
  public static JailedProcess spawn(List<String> command, Map<String, String> environment,
      String directory, JailPolicy policy, boolean pty, boolean mergeError, int rows, int columns) {
    return spawn(command, environment, directory, policy, null, pty, mergeError, rows, columns);
  }

  /**
   * {@link #spawn(List, Map, String, JailPolicy, boolean, boolean, int, int)} with a
   * {@link SocketDirectory}: a child that this call confines gets its own directory for
   * Unix sockets until it exits. A child that this call does not confine gets none.
   */
  public static JailedProcess spawn(List<String> command, Map<String, String> environment,
      String directory, JailPolicy policy, SocketDirectory sockets, boolean pty,
      boolean mergeError, int rows, int columns) {
    if (command == null || command.isEmpty()) {
      throw new IllegalArgumentException("command must not be empty");
    }
    if (JailProvider.platform().startsWith("windows-")) {
      throw new JailException("Process denied: use WindowsJail on Windows; JailPolicy is not supported",
          Map.of("command", command.get(0), "platform", JailProvider.platform()));
    }
    boolean confined = policy != null && !inherited();
    if (confined) {
      String reason = unsupportedReason();
      if (reason != null) {
        throw new JailException("Process denied: " + reason,
            Map.of("command", command.get(0), "reason", reason));
      }
    }
    Map<String, String> env = new HashMap<>(environment == null ? Map.of() : environment);
    if (policy != null) {
      env.put(MARKER, "1");
    }
    Path socketDir = confined && sockets != null ? sockets.create(policy.owner()) : null;
    if (socketDir == null) {
      return spawnCompiled(command, env, directory, policy, confined, pty, mergeError, rows,
          columns);
    }
    env.put(sockets.variable(), socketDir.toString());
    try {
      JailedProcess process = spawnCompiled(command, env, directory,
          policy.withUnixSocketDir(socketDir.toString()), true, pty, mergeError, rows, columns);
      process.onExit().whenComplete((exited, failure) -> SocketDirectory.deleteLater(socketDir));
      return process;
    } catch (RuntimeException | Error exception) {
      SocketDirectory.delete(socketDir);
      throw exception;
    }
  }

  private static JailedProcess spawnCompiled(List<String> command, Map<String, String> env,
      String directory, JailPolicy policy, boolean confined, boolean pty, boolean mergeError,
      int rows, int columns) {
    boolean linux = confined && JailProvider.platform().startsWith("linux-");
    String profile = null;
    List<String> actual = new ArrayList<>();
    int proxyPort = 0;
    int inboundPort = 0;
    if (confined && linux) {
      requirePolicyFields("bubblewrap_argv");
      proxyPort = Bubblewrap.proxyPort(policy);
      inboundPort = Bubblewrap.inboundPort(policy);
      if (proxyPort != 0) requirePolicyFields("proxy_port");
      if (inboundPort != 0) requirePolicyFields("inbound_port");
      actual.add("visjail");
      actual.addAll(Bubblewrap.compile(policy));
      String bus = policy.keychain() ? Bubblewrap.sessionBus() : null;
      if (bus != null) {
        env.put("DBUS_SESSION_BUS_ADDRESS", "unix:path=" + bus);
      }
    } else if (confined) {
      requirePolicyFields("seatbelt_profile", "owner_mark");
      profile = Seatbelt.compile(policy);
    } else {
      requirePolicyFields("unconfined");
    }
    actual.addAll(command);
    int flags = (pty ? PTY : 0) | (mergeError ? MERGE_STDERR : 0) | (confined ? CONFINED : 0);
    return spawnNative(actual, env, directory, profile, flags, rows, columns, proxyPort, inboundPort);
  }

  static JailedProcess spawnWindows(List<String> command, Map<String, String> environment,
      String directory, int context, boolean pty, boolean mergeError, int rows, int columns) {
    int flags = CONFINED | (pty ? PTY : 0) | (mergeError ? MERGE_STDERR : 0);
    return spawnNative(command, environment, directory, "windows:" + context, flags,
        rows, columns, 0, 0);
  }

  private static JailedProcess spawnNative(List<String> command, Map<String, String> environment,
      String directory, String profile, int flags, int rows, int columns,
      int proxyPort, int inboundPort) {
    List<String> pairs = environment.entrySet().stream()
        .map(entry -> entry.getKey() + "=" + entry.getValue()).toList();
    byte[] argvBytes = blob(command);
    byte[] envBytes = blob(pairs);
    MethodHandle handle = handles().get("visjail_spawn");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment argv = arena.allocate(argvBytes.length);
      MemorySegment envp = arena.allocate(envBytes.length);
      MemorySegment result = arena.allocate((long) RESULT_COUNT * Integer.BYTES);
      MemorySegment error = arena.allocate(ERROR_CAPACITY);
      MemorySegment cwd = directory == null ? MemorySegment.NULL : arena.allocateFrom(directory);
      MemorySegment sbpl = profile == null ? MemorySegment.NULL : arena.allocateFrom(profile);
      MemorySegment.copy(argvBytes, 0, argv, ValueLayout.JAVA_BYTE, 0, argvBytes.length);
      MemorySegment.copy(envBytes, 0, envp, ValueLayout.JAVA_BYTE, 0, envBytes.length);
      int status = (int) handle.invokeExact(argv, argvBytes.length, envp, envBytes.length,
          cwd, sbpl, flags, rows, columns, proxyPort, inboundPort, result, error, ERROR_CAPACITY);
      if (status != 0) {
        throw new JailException("Could not spawn confined process: " + error.getString(0),
            Map.of("status", status, "command", command.get(0)));
      }
      int process = result.getAtIndex(ValueLayout.JAVA_INT, 0);
      boolean windows = JailProvider.platform().startsWith("windows-");
      long pid = windows ? WindowsJail.processId(process) : process;
      return new JailedProcess(process,
          result.getAtIndex(ValueLayout.JAVA_INT, 1),
          result.getAtIndex(ValueLayout.JAVA_INT, 2),
          result.getAtIndex(ValueLayout.JAVA_INT, 3), (flags & PTY) != 0, pid, !windows);
    } catch (RuntimeException | Error exception) {
      throw exception;
    } catch (Throwable throwable) {
      throw new JailException("Could not invoke libvisjail: " + throwable,
          Map.of("command", command.get(0)), throwable);
    }
  }

  static int read(int fd, byte[] destination) {
    MethodHandle handle = handles().get("visjail_read");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buffer = arena.allocate(destination.length);
      int count = (int) handle.invokeExact(fd, buffer, destination.length);
      if (count > 0) {
        MemorySegment.copy(buffer, ValueLayout.JAVA_BYTE, 0, destination, 0, count);
      }
      return count;
    } catch (RuntimeException | Error exception) {
      throw exception;
    } catch (Throwable throwable) {
      throw new JailException("libvisjail read failed: " + throwable, Map.of("fd", fd), throwable);
    }
  }

  static int write(int fd, byte[] source, int offset, int length) {
    MethodHandle handle = handles().get("visjail_write");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buffer = arena.allocate(length);
      MemorySegment.copy(source, offset, buffer, ValueLayout.JAVA_BYTE, 0, length);
      return (int) handle.invokeExact(fd, buffer, length);
    } catch (RuntimeException | Error exception) {
      throw exception;
    } catch (Throwable throwable) {
      throw new JailException("libvisjail write failed: " + throwable, Map.of("fd", fd), throwable);
    }
  }

  static int close(int fd) {
    return invokeInts("visjail_close", fd, 0, null);
  }

  static int poll(int fd, int timeoutMillis) {
    return invokeInts("visjail_poll", fd, timeoutMillis, null);
  }

  static int waitFor(int pid, boolean nohang, MemorySegment answer) {
    return invokeInts("visjail_wait", pid, nohang ? 1 : 0, answer);
  }

  static int kill(int pid, int signal) {
    return invokeInts("visjail_kill", pid, signal, null);
  }

  private static synchronized MethodHandle optionalHandle(String symbol) {
    MethodHandle handle = optional.get(symbol);
    if (handle == null) {
      FunctionDescriptor type = OPTIONAL_SIGNATURES.get(symbol);
      if (type == null) {
        throw new IllegalArgumentException(symbol);
      }
      MemorySegment address = libraryLookup().find(symbol).orElseThrow(() ->
          new JailException("Process-jail library exports no " + symbol,
              Map.of("symbol", symbol)));
      handle = Linker.nativeLinker().downcallHandle(address, type);
      optional.put(symbol, handle);
    }
    return handle;
  }

  /** Call a symbol that only some platform libraries export; strings go as C strings. */
  private static int callOptional(String symbol, Object... arguments) {
    try (Arena arena = Arena.ofConfined()) {
      Object[] values = new Object[arguments.length];
      for (int i = 0; i < arguments.length; i++) {
        values[i] = arguments[i] instanceof String text ? arena.allocateFrom(text)
            : arguments[i] == null ? MemorySegment.NULL : arguments[i];
      }
      return (int) optionalHandle(symbol).invokeWithArguments(values);
    } catch (RuntimeException | Error exception) {
      throw exception;
    } catch (Throwable throwable) {
      throw new JailException("Could not invoke " + symbol + ": " + throwable,
          Map.of("symbol", symbol), throwable);
    }
  }

  /**
   * End every live process that a policy with {@code owner} confined, also one that left
   * its spawner's process tree (a double fork, a crashed parent), and return how many.
   * Each is stopped before any is killed, so none can fork past the sweep. On macOS the
   * owner is a rule of the kernel's Seatbelt profile, which a process cannot remove.
   * Bubblewrap policies carry no owner, so on other systems this ends nothing and returns 0.
   */
  public static int endConfined(String owner) {
    return endConfined(owner, null);
  }

  /**
   * {@link #endConfined(String)}, and then delete each directory that {@code sockets} made
   * for a child of {@code owner}: a spawner that was killed deleted none of them. The
   * directory of a live child of this process stays, because its exit deletes it. Only
   * macOS ends processes, so on Linux this is safe also for the owner of this process.
   */
  public static int endConfined(String owner, SocketDirectory sockets) {
    String checked = JailPolicy.owner(owner);
    if (checked == null) {
      throw new IllegalArgumentException("owner is required");
    }
    int ended = endProcesses(checked);
    if (sockets != null) {
      sockets.sweep(checked);
    }
    return ended;
  }

  private static int endProcesses(String checked) {
    if (!JailProvider.platform().startsWith("darwin-")) {
      return 0;
    }
    requirePolicyFields("owner_mark");
    int ended = callOptional("visjail_end_confined", Seatbelt.ownerService(checked));
    if (ended < 0) {
      throw new JailException("Could not end confined processes: errno " + -ended,
          Map.of("owner", checked, "errno", -ended));
    }
    return ended;
  }

  /**
   * Whether a live process that a Vis policy confined, with an owner other than
   * {@code owner} (null: any owner), holds the TCP connection from loopback
   * {@code peerPort} to loopback {@code serverPort}. A server calls this for an accepted
   * connection. The holder of the socket counts, not the process that opened it. On
   * macOS every profile carries a mark that the kernel reports. On Linux a confined
   * child has its own network namespace and reaches no host loopback port directly,
   * so this returns false.
   */
  public static boolean loopbackPeerConfined(int serverPort, int peerPort, String owner) {
    if (serverPort < 1 || serverPort > 65535 || peerPort < 1 || peerPort > 65535) {
      throw new IllegalArgumentException("ports must be between 1 and 65535");
    }
    String checked = JailPolicy.owner(owner);
    if (!JailProvider.platform().startsWith("darwin-")) {
      return false;
    }
    requirePolicyFields("owner_mark");
    int found = callOptional("visjail_loopback_peer_confined", serverPort, peerPort, Seatbelt.MARK,
        checked == null ? null : Seatbelt.ownerService(checked));
    if (found < 0) {
      throw new JailException("Could not check a loopback peer: errno " + -found,
          Map.of("serverPort", serverPort, "peerPort", peerPort, "errno", -found));
    }
    return found == 1;
  }

  /**
   * Whether a confined child can signal only its own processes: its children and their
   * descendants. macOS always limits signals to the child's own sandbox. Linux needs
   * Landlock ABI 6 (kernel 6.12); on an older kernel a child can signal every process
   * of its user. Windows answers false: use {@link WindowsJail}.
   */
  public static boolean signalScoped() {
    String platform = JailProvider.platform();
    if (platform.startsWith("darwin-")) {
      return true;
    }
    return platform.startsWith("linux-") && JailProvider.load().fields.contains("signal_scope");
  }

  private static int invokeInts(String symbol, int first, int second, MemorySegment address) {
    MethodHandle handle = handles().get(symbol);
    try {
      return switch (symbol) {
        case "visjail_close" -> (int) handle.invokeExact(first);
        case "visjail_poll", "visjail_kill" -> (int) handle.invokeExact(first, second);
        case "visjail_wait" -> (int) handle.invokeExact(first, second, address);
        default -> throw new IllegalArgumentException(symbol);
      };
    } catch (RuntimeException | Error exception) {
      throw exception;
    } catch (Throwable throwable) {
      throw new JailException("Could not invoke " + symbol + ": " + throwable,
          Map.of("symbol", symbol), throwable);
    }
  }
}
