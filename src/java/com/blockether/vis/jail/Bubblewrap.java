package com.blockether.vis.jail;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Compiles a {@link JailPolicy} to the argument list of the bubblewrap embedded
 * in {@code libvisjail}. Only bound paths exist in the child; a later bind wins,
 * which is how the deny lists override the allows.
 */
public final class Bubblewrap {
  /** Read-only code and configuration a toolchain needs to launch; {@code -try} tolerates a distro without one. */
  static final List<String> SYSTEM_READ_ROOTS = List.of("/usr", "/bin", "/sbin", "/lib", "/lib64",
      "/lib32", "/etc", "/opt", "/nix", "/run", "/var/lib");
  private static final List<String> LIB_ROOTS = List.of("/lib", "/lib64", "/lib32",
      "/usr/lib", "/usr/lib64", "/usr/lib32");
  private static final Pattern MULTIARCH = Pattern.compile("[a-z0-9_]+-linux-(gnu|musl)[a-z0-9]*");
  private static final Pattern LIBRARY =
      Pattern.compile("(?:lib[^/]*\\.so|ld[^/]*\\.so)(?:\\.[a-zA-Z0-9_.-]+)?");
  private static final List<String> LOADER_DATA = List.of("/etc/ld.so.cache", "/etc/localtime",
      "/usr/share/zoneinfo", "/etc/ssl/certs", "/etc/nsswitch.conf", "/etc/passwd", "/etc/group");
  private static final List<String> BIN_DIRS = List.of("/usr/bin", "/bin", "/usr/sbin", "/sbin",
      "/usr/local/bin", "/usr/local/sbin");

  private Bubblewrap() {}

  /** The session bus socket, when the desktop exports one. */
  static String sessionBus() {
    String runtimeDir = System.getenv("XDG_RUNTIME_DIR");
    if (runtimeDir == null || runtimeDir.isBlank()) {
      return null;
    }
    Path bus = Path.of(runtimeDir, "bus");
    return Files.exists(bus) ? bus.toString() : null;
  }

  /** Whether the child keeps the host network: a bridge owns the namespace when it has an endpoint. */
  public static boolean unshareNetwork(JailPolicy policy) {
    return policy.egress().kind() == JailPolicy.Egress.Kind.OFF && policy.inbound().isEmpty();
  }

  /** The bridged proxy port, or 0. */
  public static int proxyPort(JailPolicy policy) {
    return policy.egress().kind() == JailPolicy.Egress.Kind.PROXY ? policy.egress().proxyPort() : 0;
  }

  /** The bridged inbound port, or 0: the network bridge forwards one port, the first listed. */
  public static int inboundPort(JailPolicy policy) {
    return policy.inbound().isEmpty() ? 0 : policy.inbound().get(0);
  }

  /**
   * The entries bubblewrap can mount: it binds paths, and a glob deny rule names none.
   * Seatbelt enforces those patterns as written; here they are skipped rather than bound
   * at their literal spelling.
   */
  private static List<String> bindable(List<String> entries) {
    List<String> paths = new ArrayList<>();
    for (String entry : entries) {
      if (!JailPolicy.isPattern(entry)) {
        paths.add(entry);
      }
    }
    return paths;
  }

  /** Bind only loader files at their lookup paths. A library tree can contain host tools too. */
  private static void addLibraries(Set<String> paths, Path directory, boolean includeMultiarch) {
    if (!Files.isDirectory(directory)) return;
    try (var files = Files.newDirectoryStream(directory)) {
      for (Path file : files) {
        String name = file.getFileName().toString();
        if (LIBRARY.matcher(name).matches() && Files.isRegularFile(file)) {
          paths.add(file.toString());
          if (paths.size() > 8192) {
            throw new JailException("Process denied: too many system library paths for a worker.",
                Map.of("platform", "linux"));
          }
        } else if (includeMultiarch && MULTIARCH.matcher(name).matches()) {
          addLibraries(paths, file, false);
        }
      }
    } catch (IOException error) {
      throw new JailException("Process denied: cannot read the system library directory: " + directory,
          Map.of("platform", "linux"));
    }
  }

  public static List<String> compile(JailPolicy policy) {
    JailPolicy.Resolved resolved = policy.resolve();
    Set<String> writableDirs = new LinkedHashSet<>();
    for (String path : resolved.readWrite()) {
      if (JailPolicy.isDirectory(path)) {
        writableDirs.add(path);
      }
    }
    for (String path : resolved.unresolvedWrite()) {
      Path missing = JailPolicy.missingPath(path, true);
      if (missing == null || !inside(missing.toString(), writableDirs)) {
        throw new JailException("Process denied: Linux cannot grant write access to a missing path: " + path,
            Map.of("reason", "missing-write-path", "platform", "linux", "path", path));
      }
    }
    List<String> args = new ArrayList<>(List.of("--die-with-parent", "--proc", "/proc", "--dev", "/dev"));
    // System roots at their literal spelling: on merged-usr distros /lib64 is a symlink and
    // the ELF interpreter path is hard-coded, so a canonicalised mount point breaks every exec.
    Set<String> readOnly = new LinkedHashSet<>(
        policy.execRoot() == null ? SYSTEM_READ_ROOTS : LOADER_DATA);
    Map<String, String> libraryAliases = new LinkedHashMap<>();
    if (policy.execRoot() != null) {
      for (String root : LIB_ROOTS) {
        String real = JailPolicy.realPath(root);
        if (real != null && !root.equals(real) && LIB_ROOTS.contains(real)) {
          // Keep the ELF lookup path without mounting the same libraries twice.
          libraryAliases.put(root, real);
        } else {
          addLibraries(readOnly, Path.of(root), true);
        }
      }
    }
    readOnly.addAll(resolved.readOnly());
    for (String path : readOnly) {
      bind(args, "--ro-bind-try", path, path);
    }
    for (String path : policy.execFiles()) {
      if (!path.equals(JailPolicy.realPath(path)) || !Files.isRegularFile(Path.of(path))) {
        throw new JailException("Process denied: changed worker executable: " + path,
            Map.of("platform", "linux", "path", path));
      }
      bind(args, "--ro-bind", path, path);
    }
    Set<String> shared = new LinkedHashSet<>(resolved.readWrite());
    shared.removeAll(policy.unixSocketDirs());
    for (String path : resolved.readWrite()) {
      // A socket directory in a bound tree is there already, and a bind follows a link
      // that a process in another jail put in its place.
      if (!(policy.unixSocketDirs().contains(path) && inside(path, shared))) {
        bind(args, "--bind-try", path, path);
      }
    }
    // Only bound paths exist in the child, so a link on the way to a grant must be made
    // again; one inside a bound tree is already there.
    Set<String> bound = new LinkedHashSet<>(readOnly);
    bound.addAll(resolved.readWrite());
    Map<String, String> links = new LinkedHashMap<>(resolved.links());
    links.putAll(libraryAliases);
    for (Map.Entry<String, String> link : links.entrySet()) {
      if (!inside(link.getKey(), bound)) {
        args.add("--symlink");
        args.add(link.getValue());
        args.add(link.getKey());
      }
    }
    for (String path : bindable(resolved.denyWrite())) {
      bind(args, "--ro-bind-try", path, path);
    }
    List<String> maskedDirs = new ArrayList<>();
    for (String path : bindable(resolved.denyRead())) {
      if (JailPolicy.isDirectory(path)) {
        args.add("--tmpfs");
        args.add(path);
        maskedDirs.add(path);
      } else {
        bind(args, "--ro-bind-try", "/dev/null", path);
      }
    }
    // A denied binary is masked with a character device so execve fails, at its own path
    // and at every existing bin-dir alias of its name, since merged-usr mounts both.
    Set<String> masked = new LinkedHashSet<>();
    for (String path : bindable(resolved.denyExec())) {
      String name = Path.of(path).getFileName().toString();
      masked.add(path);
      for (String dir : BIN_DIRS) {
        masked.add(dir + "/" + name);
      }
    }
    for (String path : masked) {
      if (Files.exists(Path.of(path))) {
        bind(args, "--ro-bind-try", "/dev/null", path);
      }
    }
    String bus = policy.keychain() ? sessionBus() : null;
    if (bus != null) {
      bind(args, "--ro-bind-try", bus, bus);
    }
    if (unshareNetwork(policy)) {
      args.add("--unshare-net");
    }
    // A later mount can need a path inside a masked directory. Lock these
    // directories only after all the mounts are in place.
    for (String path : maskedDirs) {
      args.add("--remount-ro");
      args.add(path);
    }
    // Keep explicit writable mounts, but refuse writes to synthetic parents.
    args.add("--remount-ro");
    args.add("/");
    args.add("--");
    return args;
  }

  private static void bind(List<String> args, String flag, String source, String target) {
    args.add(flag);
    args.add(source);
    args.add(target);
  }

  private static boolean inside(String path, Set<String> roots) {
    for (String root : roots) {
      if (path.equals(root) || path.startsWith(root.endsWith("/") ? root : root + "/")) {
        return true;
      }
    }
    return false;
  }
}
