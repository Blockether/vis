package com.blockether.vis.jail;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Map;

/** Loads the Windows jail without adding writable directories to the process DLL search path. */
final class WindowsLibrary {
  private static final int SEARCH_DLL_LOAD_DIR = 0x00000100;
  private static final int SEARCH_SYSTEM32 = 0x00000800;
  private static final Map<String, FunctionDescriptor> SIGNATURES = Map.of(
      "LoadLibraryExW", FunctionDescriptor.of(ValueLayout.ADDRESS,
          ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT));

  private WindowsLibrary() {}

  static void load(Path library) {
    load(loader(), library.toAbsolutePath());
  }

  private static MethodHandle loader() {
    // kernel32 is a Windows KnownDLL, not an application or PATH lookup.
    // Modules remain referenced for the host process lifetime.
    SymbolLookup kernel = SymbolLookup.libraryLookup("kernel32.dll", Arena.global());
    return Linker.nativeLinker().downcallHandle(
        kernel.find("LoadLibraryExW").orElseThrow(), SIGNATURES.get("LoadLibraryExW"));
  }

  private static void load(MethodHandle loader, Path path) {
    try (Arena arena = Arena.ofConfined()) {
      byte[] bytes = (path.toString() + '\0').getBytes(StandardCharsets.UTF_16LE);
      MemorySegment name = arena.allocate(bytes.length, 2);
      name.copyFrom(MemorySegment.ofArray(bytes));
      MemorySegment module;
      try {
        module = (MemorySegment) loader.invokeExact(name, MemorySegment.NULL,
            SEARCH_DLL_LOAD_DIR | SEARCH_SYSTEM32);
      } catch (Throwable error) {
        throw new JailException("Could not load Windows jail library: " + path,
            Map.of("library", path.toString()), error);
      }
      if (MemorySegment.NULL.equals(module)) {
        throw new JailException("Windows refused to load jail library or its bundled dependencies: "
            + path, Map.of("library", path.toString()));
      }
    }
  }
}
