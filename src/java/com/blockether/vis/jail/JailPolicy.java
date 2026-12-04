package com.blockether.vis.jail;

import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * One confinement policy for a spawned child: the same value compiles to a
 * Seatbelt profile on macOS and to bubblewrap arguments on Linux.
 *
 * <p>Paths may start with {@code ~}. Writes are allowed only under
 * {@code readWrite}; reads under {@code readWrite}, {@code readOnly} and the
 * platform's own code and configuration; a deny list always wins. The temp
 * directories and the platform read roots are the compiler's to add, so a
 * caller names only the session's directories. {@code unixConnect} contains exact
 * local control sockets a child may dial. Under each {@code unixSocketDirs} directory the
 * child may write, bind local sockets and dial them, so a host program that the child
 * starts can make its own control sockets there (Vis #474). Such a directory is granted as
 * written and not resolved: name its real path. {@code inbound} ports are additionally
 * reachable on every interface; loopback listeners are always allowed. On macOS, a
 * child may signal only the processes it started, and their descendants. Bubblewrap on
 * Linux has no PID namespace, so a child there can signal every process of its user.
 * {@code keychain} opens the OS credential store: the Security services and
 * keychain databases on macOS, the D-Bus session bus on Linux.
 *
 * <p>A deny entry may be a glob pattern ({@code *} inside a segment, {@code **} across
 * directories, {@code ?}, {@code [] } and {@code {}}). Seatbelt enforces a pattern as
 * written, so files that appear later are denied too; bubblewrap mounts paths and skips
 * what it cannot express, so a policy that must hold on Linux also names exact paths.
 * Workers set {@code execRoot} to their runtime directory. They get private scratch
 * instead of shared temp roots, and {@code execFiles} grants individual host programs.
 */
public record JailPolicy(List<String> readWrite, List<String> readOnly, List<String> denyRead,
    List<String> denyWrite, List<String> denyExec, List<String> unixConnect,
    List<String> unixSocketDirs, Egress egress, List<Integer> inbound, boolean keychain,
    String owner, List<String> execFiles, String execRoot) {

  /** What an owner may be: it becomes part of a Mach service name in the profile. */
  private static final Pattern OWNER = Pattern.compile("[A-Za-z0-9._-]{1,64}");

  /**
   * Where a child's outbound sockets may go: nowhere, one loopback proxy port, or anywhere.
   *
   * <p>A proxy egress with {@code loopback} also lets the child connect directly to every
   * loopback port except {@code loopbackDeny}; the proxy port itself stays reachable. On
   * macOS the child shares the host's loopback, so this reaches its own listeners and the
   * host's loopback services; Seatbelt's {@code localhost} also covers the host's other
   * addresses. On Linux the child has its own network namespace: its own
   * listeners are always reachable, and host loopback services only through the proxy.
   */
  public record Egress(Kind kind, int proxyPort, boolean loopback, List<Integer> loopbackDeny) {
    public enum Kind { OFF, PROXY, OPEN }

    public static final Egress OFF = new Egress(Kind.OFF, 0, false, List.of());
    public static final Egress OPEN = new Egress(Kind.OPEN, 0, false, List.of());

    public Egress {
      loopbackDeny = loopback ? ports(loopbackDeny) : List.of();
    }

    public static Egress proxy(int port) {
      return proxy(port, false, List.of());
    }

    public static Egress proxy(int port, boolean loopback, List<Integer> loopbackDeny) {
      if (port < 1 || port > 65535) {
        throw new IllegalArgumentException("proxy port must be between 1 and 65535: " + port);
      }
      return new Egress(Kind.PROXY, port, loopback, loopbackDeny);
    }
  }

  public JailPolicy {
    readWrite = strings(readWrite);
    readOnly = strings(readOnly);
    denyRead = strings(denyRead);
    denyWrite = strings(denyWrite);
    denyExec = strings(denyExec);
    execFiles = strings(execFiles);
    if (!execFiles.isEmpty() && execRoot == null) {
      throw new IllegalArgumentException("Host executables require a worker profile.");
    }
    unixConnect = strings(unixConnect);
    unixSocketDirs = strings(unixSocketDirs);
    egress = egress == null ? Egress.OFF : egress;
    inbound = ports(inbound);
    owner = owner(owner);
  }

  /** A policy with the default executable scope. */
  public JailPolicy(List<String> readWrite, List<String> readOnly, List<String> denyRead,
      List<String> denyWrite, List<String> denyExec, List<String> unixConnect,
      List<String> unixSocketDirs, Egress egress, List<Integer> inbound, boolean keychain,
      String owner) {
    this(readWrite, readOnly, denyRead, denyWrite, denyExec, unixConnect, unixSocketDirs,
        egress, inbound, keychain, owner, List.of(), null);
  }

  /** A policy without socket directories. */
  public JailPolicy(List<String> readWrite, List<String> readOnly, List<String> denyRead,
      List<String> denyWrite, List<String> denyExec, List<String> unixConnect, Egress egress,
      List<Integer> inbound, boolean keychain, String owner) {
    this(readWrite, readOnly, denyRead, denyWrite, denyExec, unixConnect, List.of(), egress,
        inbound, keychain, owner);
  }

  /** A policy with no owner: nothing can find its processes later. */
  public JailPolicy(List<String> readWrite, List<String> readOnly, List<String> denyRead,
      List<String> denyWrite, List<String> denyExec, List<String> unixConnect, Egress egress,
      List<Integer> inbound, boolean keychain) {
    this(readWrite, readOnly, denyRead, denyWrite, denyExec, unixConnect, egress, inbound,
        keychain, null);
  }

  /** This policy with one more socket directory. */
  JailPolicy withUnixSocketDir(String dir) {
    List<String> dirs = new ArrayList<>(unixSocketDirs);
    dirs.add(dir);
    return new JailPolicy(readWrite, readOnly, denyRead, denyWrite, denyExec, unixConnect, dirs,
        egress, inbound, keychain, owner, execFiles, execRoot);
  }

  /** A blank owner is none; any other value must be 1 to 64 of {@code A-Z a-z 0-9 . _ -}. */
  static String owner(String value) {
    if (value == null || value.isBlank()) {
      return null;
    }
    if (!OWNER.matcher(value).matches()) {
      throw new IllegalArgumentException("owner must be 1 to 64 of A-Z a-z 0-9 . _ -: " + value);
    }
    return value;
  }

  private static List<String> strings(List<String> values) {
    if (values == null) {
      return List.of();
    }
    Set<String> distinct = new LinkedHashSet<>();
    for (String value : values) {
      if (value != null && !value.isBlank()) {
        distinct.add(value);
      }
    }
    return List.copyOf(distinct);
  }

  private static List<Integer> ports(List<Integer> values) {
    if (values == null) {
      return List.of();
    }
    Set<Integer> distinct = new LinkedHashSet<>();
    for (Integer port : values) {
      if (port == null || port < 1 || port > 65535) {
        throw new IllegalArgumentException("port must be between 1 and 65535: " + port);
      }
      distinct.add(port);
    }
    return List.copyOf(distinct);
  }

  /** {@code ~} and {@code ~/…} against {@code user.home}; anything else verbatim. */
  static String expandHome(String path) {
    String home = System.getProperty("user.home");
    if (path.equals("~")) {
      return home;
    }
    if (path.startsWith("~/")) {
      return home + path.substring(1);
    }
    return path;
  }

  /** The canonical real path, or null when it does not resolve. Both enforcers match resolved paths. */
  static String realPath(String path) {
    try {
      return Path.of(expandHome(path)).toRealPath().toString();
    } catch (java.io.IOException | InvalidPathException | SecurityException e) {
      return null;
    }
  }

  /** A missing name below a real directory. Never resolve through a dangling link. */
  static Path missingPath(String path, boolean allowMissingParents) {
    try {
      Path leaf = Path.of(expandHome(path)).toAbsolutePath();
      Path parent = leaf.getParent();
      if (!missingName(leaf) || parent == null) {
        return null;
      }
      if (allowMissingParents) {
        while (parent.getParent() != null && missingName(parent)) {
          parent = parent.getParent();
        }
      }
      Path real = parent.toRealPath();
      return Files.isDirectory(real) ? real.resolve(parent.relativize(leaf)) : null;
    } catch (java.io.IOException | InvalidPathException | SecurityException e) {
      return null;
    }
  }

  private static boolean missingName(Path path) {
    String name = path.getFileName().toString();
    return !name.equals(".") && !name.equals("..") && Files.notExists(path, LinkOption.NOFOLLOW_LINKS);
  }

  /** A deny target keeps its expanded spelling when it cannot be canonicalized. */
  static String denyPath(String path) {
    String real = realPath(path);
    if (real != null) {
      return real;
    }
    Path missing = isPattern(path) ? null : missingPath(path, true);
    return missing == null ? expandHome(path) : missing.toString();
  }

  static List<String> realPaths(List<String> paths) {
    Set<String> distinct = new LinkedHashSet<>();
    for (String path : paths) {
      String real = realPath(path);
      if (real != null) {
        distinct.add(real);
      }
    }
    return List.copyOf(distinct);
  }

  static List<String> denyPaths(List<String> paths) {
    Set<String> distinct = new LinkedHashSet<>();
    for (String path : paths) {
      distinct.add(denyPath(path));
    }
    return List.copyOf(distinct);
  }

  /** The always-writable temp directories a child cannot run without. */
  static List<String> tempDirs() {
    List<String> dirs = new ArrayList<>();
    dirs.add(System.getProperty("java.io.tmpdir"));
    dirs.add("/tmp");
    return dirs;
  }

  /**
   * The policy with every path resolved and the temp and socket directories granted. A
   * socket directory is granted as written: every jail can write {@code /tmp}, so a process
   * can put a link in the place of a new directory, and a resolved grant follows that link.
   */
  Resolved resolve() {
    List<String> rw = new ArrayList<>(readWrite);
    if (execRoot == null) rw.addAll(tempDirs());
    List<String> granted = new ArrayList<>(rw);
    granted.addAll(readOnly);
    Set<String> writable = new LinkedHashSet<>();
    List<String> unresolvedWrite = new ArrayList<>();
    for (String path : readWrite) {
      String real = realPath(path);
      if (real == null) {
        unresolvedWrite.add(path);
      } else {
        writable.add(real);
      }
    }
    if (execRoot == null) writable.addAll(realPaths(tempDirs()));
    writable.addAll(unixSocketDirs);
    return new Resolved(List.copyOf(writable), List.copyOf(unresolvedWrite), realPaths(readOnly),
        denyPaths(denyRead), denyPaths(denyWrite), denyPaths(denyExec), links(granted));
  }

  /**
   * Real grants and the write paths that need a platform-specific decision.
   * {@code links} maps the links on the way to a grant to their targets.
   */
  record Resolved(List<String> readWrite, List<String> unresolvedWrite, List<String> readOnly,
      List<String> denyRead, List<String> denyWrite, List<String> denyExec, Map<String, String> links) {}

  /** More links than this on one path is a loop; the kernel gives up near the same depth. */
  private static final int MAX_LINKS = 40;

  /**
   * Every symbolic link that a lookup of a granted path walks through, as the link's own
   * path (under its real parent) mapped to its stored target. A grant resolves to a real
   * path, so without these a child that runs {@code java/current/bin/java} is refused at
   * the link {@code current}, although the directory behind it is granted.
   */
  static Map<String, String> links(List<String> paths) {
    Map<String, String> links = new LinkedHashMap<>();
    for (String path : paths) {
      try {
        follow(Path.of(expandHome(path)).toAbsolutePath(), links, new int[] {0});
      } catch (java.io.IOException | InvalidPathException | SecurityException e) {
        // A path that does not resolve is not granted either: it has no links to keep.
      }
    }
    return Collections.unmodifiableMap(links);
  }

  private static Path follow(Path path, Map<String, String> links, int[] hops)
      throws java.io.IOException {
    Path current = path.getRoot();
    for (Path name : path) {
      String part = name.toString();
      if (part.equals(".")) {
        continue;
      }
      if (part.equals("..")) {
        Path parent = current.getParent();
        current = parent == null ? current : parent;
        continue;
      }
      Path next = current.resolve(part);
      if (!Files.isSymbolicLink(next)) {
        current = next;
        continue;
      }
      if (++hops[0] > MAX_LINKS) {
        throw new java.io.IOException("Too many symbolic links: " + path);
      }
      Path target = Files.readSymbolicLink(next);
      links.putIfAbsent(next.toString(), target.toString());
      current = follow(current.resolve(target), links, hops);
    }
    return current;
  }

  /** True when a deny entry is a PATTERN rather than one path. */
  static boolean isPattern(String value) {
    return value.indexOf('*') >= 0 || value.indexOf('?') >= 0 || value.indexOf('[') >= 0
        || value.indexOf('{') >= 0;
  }

  static boolean isDirectory(String path) {
    return Files.isDirectory(Path.of(path));
  }
}
