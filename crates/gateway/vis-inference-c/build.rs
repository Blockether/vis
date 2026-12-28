//! Builds the C engine in `c/src` into one static library with run-time kernel dispatch.

use std::env;
use std::path::PathBuf;

const SOURCES: [&str; 15] = [
    "d1.c",
    "d1_api.c",
    "d3.c",
    "d3_api.c",
    "frontend.c",
    "model.c",
    "wav.c",
    "dispatch.c",
    "threads.c",
    "cores.c",
    "bert.c",
    "bert_tok.c",
    "spm.c",
    "bpe.c",
    "vad.c",
];

fn base() -> cc::Build {
    let mut build = cc::Build::new();
    build
        .std("c99")
        .opt_level(3)
        .warnings(false)
        .define("TSTT_GIGAAM", None)
        .define("TSTT_NO_SERVE", None);
    // The mobile loader only needs GigaAM. Other decoders share its object file.
    if matches!(
        env::var("CARGO_CFG_TARGET_OS").as_deref(),
        Ok("ios" | "android")
    ) {
        build.define("TSTT_NO_TDT", None);
    } else {
        build.define("TSTT_COHERE", None);
    }
    if env::var("CARGO_CFG_TARGET_OS").as_deref() == Ok("windows") {
        // Windows 10, as Rust needs. LLVM-MinGW hides what came after Windows 7.
        build.define("_WIN32_WINNT", "0x0A00");
    }
    if env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc") {
        // The engine uses GCC atomic builtins; MSVC cl lacks them.
        build.compiler("clang-cl");
    }
    build
}

fn kernel(name: &str, source: &str, flags: &[&str], defines: &[&str]) {
    table(
        &format!("tstt_kernels_{name}"),
        "TSTT_KNAME",
        source,
        flags,
        defines,
    );
}

/// The float loops of the GigaAM encoder for one instruction set.
fn giga_loops(name: &str, flags: &[&str], defines: &[&str]) {
    let name = format!("tstt_giga_loops_{name}");
    table(&name, "GIGA_LOOPS_NAME", "giga_loops.c", flags, defines);
}

/// One table of kernels: `source`, compiled with its own instruction set flags.
fn table(name: &str, name_macro: &str, source: &str, flags: &[&str], defines: &[&str]) {
    let mut build = base();
    build
        .file(format!("c/src/{source}"))
        .define(name_macro, name);
    for flag in flags {
        build.flag(flag);
    }
    for define in defines {
        build.define(define, None);
    }
    build.compile(name);
}

/// Builds the kernels for SME2, which Apple M4 and later have. False when the target or the installed Xcode has none.
fn sme() -> bool {
    if env::var("CARGO_CFG_TARGET_VENDOR").as_deref() != Ok("apple")
        || env::var("CARGO_CFG_TARGET_ARCH").as_deref() != Ok("aarch64")
    {
        return false;
    }
    // Rust links without the runtime library of clang, which holds the support routines of SME.
    let library = match (
        env::var("CARGO_CFG_TARGET_OS").as_deref(),
        env::var("CARGO_CFG_TARGET_ABI").as_deref(),
    ) {
        (Ok("macos"), _) => "clang_rt.osx",
        (Ok("ios"), Ok("sim")) => "clang_rt.iossim",
        _ => "clang_rt.ios",
    };
    let output = base()
        .get_compiler()
        .to_command()
        .arg("--print-runtime-dir")
        .output();
    let folder = output
        .map(|output| PathBuf::from(String::from_utf8_lossy(&output.stdout).trim()))
        .unwrap_or_default();
    if !folder.join(format!("lib{library}.a")).exists() {
        return false;
    }
    // The path holds the version of clang: another Xcode needs a new search path.
    println!("cargo:rerun-if-changed={}", folder.display());
    // An older Xcode knows the flag, but not the header.
    let built = base()
        .cargo_warnings(false)
        .file("c/src/kernels_arm64_sme.c")
        .flag("-march=armv8.2-a+dotprod+sme2")
        .try_compile("tstt_sme")
        .is_ok();
    if built {
        println!("cargo:rustc-link-search=native={}", folder.display());
        println!("cargo:rustc-link-lib={library}");
    }
    built
}

/// Packed int8 products for one instruction set.
fn panels(name: &str, source: &str, flags: &[&str]) {
    table(
        &format!("tstt_panels_{name}"),
        "TSTT_PNAME",
        source,
        flags,
        &[],
    );
}

/// The kernel tables for this target, each compiled with its own instruction set flags.
fn kernel_tables(arch: &str, sme: bool) {
    match arch {
        "x86_64" => {
            kernel("base", "kernels.c", &[], &[]);
            giga_loops("base", &[], &[]);
            giga_loops("avx2", &["-mavx2", "-mfma"], &[]);
            giga_loops("avx512", &["-mfma", "-mavx512f", "-mavx512dq"], &[]);
            kernel(
                "avx2",
                "kernels.c",
                &["-mavx2", "-mfma"],
                &["TSTT_EMIT_X86_VNNI_TABLE"],
            );
            kernel(
                "vnni",
                "kernels_x86_vnni.c",
                &["-mavx2", "-mfma", "-mavxvnni"],
                &[],
            );
            panels("avx2", "kernels_x86_panels.c", &["-mavx2", "-mfma"]);
            let avx512 = ["-mavx512f", "-mavx512bw", "-mavx512vl", "-mavx512vnni"];
            panels("avx512", "kernels_x86_panels.c", &avx512);
        }
        "aarch64" => {
            kernel(
                "neon",
                "kernels.c",
                &["-march=armv8-a"],
                &["TSTT_NO_DOTPROD", "TSTT_EMIT_ARM64_TABLES"],
            );
            kernel(
                "dotprod",
                "kernels_arm64_sdot.c",
                &["-march=armv8.2-a+dotprod"],
                &[],
            );
            kernel(
                "fp16",
                "kernels_arm64_fp16.c",
                &["-march=armv8.2-a+dotprod+fp16"],
                &[],
            );
            let i8mm = ["-march=armv8.2-a+dotprod+i8mm"];
            kernel("i8mm_rows", "kernels_arm64_i8mm.c", &i8mm, &[]);
            panels("i8mm", "kernels_arm64_i8mm_panels.c", &i8mm);
            let define: &[&str] = if sme { &["TSTT_SME"] } else { &[] };
            giga_loops("neon", &["-march=armv8-a"], define);
        }
        _ => {}
    }
}

fn main() {
    // Most crates wait for this script, so the two engines build at the same time.
    std::thread::scope(|scope| {
        scope.spawn(zonos);
        speech();
    });
}

/// Builds the speech engine in `c/src` and its kernel tables.
fn speech() {
    // Cargo scans the directory recursively. A stale file entry forces a rebuild on every run.
    println!("cargo:rerun-if-changed=c/src");
    println!("cargo:rerun-if-changed=build.rs");
    let arch = env::var("CARGO_CFG_TARGET_ARCH").unwrap_or_default();
    let sme = sme();
    let mut lib = base();
    lib.std("c11").include("c/d3-headers");
    println!("cargo:rerun-if-changed=c/d3-headers");
    for source in SOURCES {
        lib.file(format!("c/src/{source}"));
    }
    match arch.as_str() {
        "x86_64" => {
            lib.define("TSTT_DISPATCH_X86", None);
        }
        "aarch64" => {
            lib.define("TSTT_DISPATCH_ARM64", None);
            if sme {
                lib.define("TSTT_SME", None);
            }
        }
        _ => {
            lib.file("c/src/kernels.c").file("c/src/giga_loops.c");
            lib.define("GIGA_LOOPS_NAME", "tstt_giga_loops_default");
        }
    }
    // GNU ld scans archives once. Dispatch must reference the tables before their archives.
    lib.compile("tstt");
    kernel_tables(&arch, sme);
    if env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("windows") {
        println!("cargo:rustc-link-lib=m");
        println!("cargo:rustc-link-lib=pthread");
    }
}

/// Builds the ZONOS3 C++ engine on ggml (CPU only) and links it statically.
fn zonos() {
    println!("cargo:rerun-if-changed=zonos");
    let mut config = cmake::Config::new("zonos");
    // On macOS an auto-detected sccache can exceed the socket path limit in a worker's TMPDIR.
    // CMake still honors an explicit compiler launcher.
    if cfg!(target_os = "macos") {
        config.define("GGML_CCACHE", "OFF");
    }
    // ggml cannot build portable ARM64 kernels with the MSVC compiler.
    if env::var("TARGET").as_deref() == Ok("aarch64-pc-windows-msvc") {
        config.generator_toolset("ClangCL").cxxflag("/EHsc");
    }
    let out = config
        .profile("Release")
        .define("BUILD_SHARED_LIBS", "OFF")
        .build();
    println!("cargo:rustc-link-search=native={}/lib", out.display());
    // GNU ld scans archives once: users before their dependencies.
    for lib in ["vis-zonos", "zonos3-lmdb", "ggml", "ggml-cpu", "ggml-base"] {
        println!("cargo:rustc-link-lib=static={lib}");
    }
    match env::var("CARGO_CFG_TARGET_OS").as_deref() {
        Ok("macos" | "ios") => {
            println!("cargo:rustc-link-lib=c++");
            println!("cargo:rustc-link-lib=framework=Accelerate");
        }
        // ggml reads the name of the CPU from the registry.
        Ok("windows") => println!("cargo:rustc-link-lib=advapi32"),
        _ => println!("cargo:rustc-link-lib=stdc++"),
    }
}
