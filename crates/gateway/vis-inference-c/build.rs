//! Builds the C engine in `c/src` into one static library with run-time kernel dispatch.

use std::env;

const SOURCES: [&str; 14] = [
    "d1.c",
    "d1_api.c",
    "d3.c",
    "d3_api.c",
    "frontend.c",
    "model.c",
    "wav.c",
    "dispatch.c",
    "threads.c",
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
        .define("TSTT_COHERE", None)
        .define("TSTT_GIGAAM", None)
        .define("TSTT_SUPERTONIC", None)
        .define("TSTT_NO_SERVE", None);
    if env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc") {
        // The engine uses GCC atomic builtins; MSVC cl lacks them.
        build.compiler("clang-cl");
    }
    build
}

fn kernel(name: &str, source: &str, flags: &[&str], defines: &[&str]) {
    let mut build = base();
    build
        .file(format!("c/src/{source}"))
        .define("TSTT_KNAME", format!("tstt_kernels_{name}").as_str());
    for flag in flags {
        build.flag(flag);
    }
    for define in defines {
        build.define(define, None);
    }
    build.compile(&format!("tstt_kernels_{name}"));
}

/// The headers and kernel sources the C files include: a change in any of them rebuilds the library.
const HEADERS: [&str; 20] = [
    "d1.h",
    "d1_tokens.h",
    "generate.h",
    "gigaam.inc",
    "d1_api.h",
    "llama_pin.h",
    "d3.h",
    "d3_tokens.h",
    "d3_api.h",
    "kernels.h",
    "simd.h",
    "internal.h",
    "tstt.h",
    "bert.h",
    "spm.h",
    "bpe.h",
    "kernels.c",
    "kernels_x86_vnni.c",
    "kernels_arm64_sdot.c",
    "kernels_arm64_fp16.c",
];

/// One line per file: a directory's own mtime does not change when a file inside it is edited.
fn rerun_lines() {
    for source in SOURCES {
        println!("cargo:rerun-if-changed=c/src/{source}");
    }
    for source in HEADERS {
        println!("cargo:rerun-if-changed=c/src/{source}");
    }
    println!("cargo:rerun-if-changed=build.rs");
}

/// The kernel tables for this target, each compiled with its own instruction set flags.
fn kernel_tables(arch: &str) {
    match arch {
        "x86_64" => {
            kernel("base", "kernels.c", &[], &[]);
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
        }
        _ => {}
    }
}

fn main() {
    rerun_lines();
    let arch = env::var("CARGO_CFG_TARGET_ARCH").unwrap_or_default();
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
        }
        _ => {
            lib.file("c/src/kernels.c");
        }
    }
    // GNU ld scans archives once. Dispatch must reference the tables before their archives.
    lib.compile("tstt");
    kernel_tables(&arch);
    if env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("windows") {
        println!("cargo:rustc-link-lib=m");
        println!("cargo:rustc-link-lib=pthread");
    }
    zonos();
}

/// Builds the ZONOS3 C++ engine on ggml (CPU only) and links it statically.
fn zonos() {
    println!("cargo:rerun-if-changed=zonos");
    let mut config = cmake::Config::new("zonos");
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
        Ok("windows") => {}
        _ => println!("cargo:rustc-link-lib=stdc++"),
    }
}
