package com.blockether.vis.jail;

import charred.CharReader;
import charred.JSONReader;
import java.io.IOException;
import java.io.InputStream;
import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/** Resolve a Vis prebuild, check its bytes, and negotiate the jail ABI before use. */
final class JailProvider {
  private static final int ABI = 1;
  private static final int MAX_CAPABILITIES = 4096;
  private static final Map<String, FunctionDescriptor> SIGNATURES = Map.of(
      "visjail_abi_version", FunctionDescriptor.of(ValueLayout.JAVA_INT),
      "visjail_capabilities", FunctionDescriptor.of(ValueLayout.ADDRESS));
  private static JailProvider provider;

  final SymbolLookup lookup;
  final Set<String> fields;

  private JailProvider(SymbolLookup lookup, Set<String> fields) {
    this.lookup = lookup;
    this.fields = fields;
  }

  static String platform() {
    String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
    String arch = System.getProperty("os.arch", "").toLowerCase(Locale.ROOT);
    String system = os.contains("mac") || os.contains("darwin") ? "darwin"
        : os.contains("linux") ? "linux" : os.contains("windows") ? "windows" : null;
    String machine = switch (arch) {
      case "aarch64", "arm64" -> "arm64";
      case "x86_64", "amd64", "x64" -> "x64";
      default -> null;
    };
    if (system == null || machine == null || (system.equals("windows") && !machine.equals("x64"))) {
      throw new JailException("Unsupported jail platform: " + os + " " + arch,
          Map.of("os", os, "arch", arch));
    }
    return system + "-" + machine;
  }

  static synchronized JailProvider load() {
    if (provider != null) return provider;
    String platform = platform();
    String os = platform.substring(0, platform.indexOf('-'));
    String prefix = "/vis-jail/prebuilds/" + platform + "/";
    String name = switch (os) {
      case "darwin" -> "libvisjail.dylib";
      case "windows" -> "visjail.dll";
      default -> "libvisjail.so";
    };
    try {
      byte[] library = verifiedResource(prefix, name);
      boolean windows = os.equals("windows");
      byte[] helper = windows ? verifiedResource(prefix, "visjail-ui.exe") : null;
      Path directory = Files.createTempDirectory("vis-jail-");
      directory.toFile().deleteOnExit();
      Path path = stage(directory, name, library);
      if (windows) {
        stage(directory, "visjail-ui.exe", helper);
        WindowsLibrary.load(path);
      }
      Arena arena = Arena.ofShared();
      boolean loaded = false;
      try {
        SymbolLookup lookup = SymbolLookup.libraryLookup(path, arena);
        int abi = (int) link(lookup, "visjail_abi_version").invokeExact();
        if (abi != ABI) {
          throw new JailException("Unsupported visjail ABI: " + abi + " (expected " + ABI + ")",
              Map.of("abi", abi, "expected", ABI));
        }
        MemorySegment data = (MemorySegment) link(lookup, "visjail_capabilities").invokeExact();
        if (data.equals(MemorySegment.NULL)) throw new IOException("No visjail capabilities");
        Set<String> fields = parse(data.reinterpret(MAX_CAPABILITIES).getString(0), os,
            windows ? "copy-in" : "live-path");
        provider = new JailProvider(lookup, fields);
        loaded = true;
        return provider;
      } finally {
        if (!loaded) arena.close();
      }
    } catch (RuntimeException | Error failure) {
      throw failure;
    } catch (Throwable failure) {
      throw new JailException("Could not load " + name + ": " + failure.getMessage(),
          Map.of("platform", platform), failure);
    }
  }

  @SuppressWarnings("try") // JSONReader.close declares Exception.
  private static Set<String> parse(String json, String os, String profile) throws Exception {
    try (JSONReader reader = new JSONReader(null, null, null, null, null)) {
      reader.beginParse(new CharReader(json));
      if (!(reader.readObject() instanceof Map<?, ?> caps)
          || !os.equals(caps.get("platform")) || !profile.equals(caps.get("profile"))
          || !(caps.get("policy_fields") instanceof List<?> policyFields)) {
        throw new IOException("Invalid visjail capabilities for " + os + " / " + profile);
      }
      Set<String> fields = new HashSet<>();
      for (Object value : policyFields) {
        if (!(value instanceof String field) || field.isBlank() || !fields.add(field)) {
          throw new IOException("Invalid visjail policy_fields");
        }
      }
      return Set.copyOf(fields);
    }
  }

  static void requireFields(String... fields) {
    Set<String> supported = load().fields;
    for (String field : fields) {
      if (!supported.contains(field)) {
        throw new JailException("The jail provider does not support policy field: " + field,
            Map.of("field", field));
      }
    }
  }

  private static MethodHandle link(SymbolLookup lookup, String symbol) {
    MemorySegment address = lookup.find(symbol).orElseThrow(() ->
        new JailException("Process-jail library exports no " + symbol, Map.of("symbol", symbol)));
    return Linker.nativeLinker().downcallHandle(address, SIGNATURES.get(symbol));
  }

  private static byte[] resource(String path) throws IOException {
    try (InputStream input = JailProvider.class.getResourceAsStream(path)) {
      if (input == null) throw new IOException("Missing Vis jail prebuild resource " + path);
      return input.readAllBytes();
    }
  }

  private static byte[] verifiedResource(String prefix, String name)
      throws IOException, NoSuchAlgorithmException {
    byte[] data = resource(prefix + name);
    String expected = new String(resource(prefix + name + ".sha256"), StandardCharsets.US_ASCII).trim();
    String actual = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(data));
    if (!actual.equals(expected)) throw new IOException("SHA-256 mismatch for " + prefix + name);
    return data;
  }

  private static Path stage(Path directory, String name, byte[] bytes) throws IOException {
    Path path = directory.resolve(name);
    Files.write(path, bytes).toFile().deleteOnExit();
    return path;
  }
}
