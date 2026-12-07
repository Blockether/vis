//! Open the release-owned libraries by absolute path. No link-time runtime.

mod abi;
mod asr;
pub use asr::{AsrAbort, AsrConfig, AsrModel, AsrRequest};
mod decision;
pub use decision::{DecisionRow, DecisionSession, Heads};
mod qwen;
pub use qwen::{Qwen, QwenChunk, QwenReference};
mod speech;
mod vibe_tts;
pub use vibe_tts::{VibeTts, VibeVoicePrompt};

use libloading::Library;
pub use speech::{Chunk, Recognizer, Voice};
use std::{
    ffi::{CStr, c_char},
    path::Path,
};

#[cfg(target_os = "macos")]
const NAMES: (&str, &str) = ("libonnxruntime.dylib", "libsherpa-onnx-c-api.dylib");
#[cfg(target_os = "windows")]
const NAMES: (&str, &str) = ("onnxruntime.dll", "sherpa-onnx-c-api.dll");
#[cfg(all(unix, not(target_os = "macos")))]
const NAMES: (&str, &str) = ("libonnxruntime.so", "libsherpa-onnx-c-api.so");

/// The backend is shared by the batch worker and the direct ORT runner.
#[derive(Debug)]
pub struct Runtime {
    _sherpa: Library,
    _ort: Library,
}

fn open(path: &Path) -> Result<Library, String> {
    if !path.is_absolute() || !path.is_file() {
        return Err("The inference sidecar is missing".into());
    }
    #[cfg(unix)]
    {
        // Both libraries come from the release directory. Resolve dependencies now.
        unsafe {
            libloading::os::unix::Library::open(
                Some(path),
                libloading::os::unix::RTLD_NOW | libloading::os::unix::RTLD_LOCAL,
            )
        }
        .map(Into::into)
        .map_err(|_| "Cannot open the inference sidecar".into())
    }
    #[cfg(windows)]
    {
        use libloading::os::windows::{
            LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR, LOAD_LIBRARY_SEARCH_SYSTEM32, Library,
        };
        // Do not search the current directory or PATH for transitive DLLs.
        unsafe {
            Library::load_with_flags(
                path,
                LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR | LOAD_LIBRARY_SEARCH_SYSTEM32,
            )
        }
        .map(Into::into)
        .map_err(|_| "Cannot open the inference sidecar".into())
    }
}

impl Runtime {
    /// Check both runtime versions before exposing a model port.
    pub fn load(dir: &Path) -> Result<Self, String> {
        let ort_path = dir.join(NAMES.0);
        let ort = open(&ort_path)?;
        let sherpa = open(&dir.join(NAMES.1))?;
        // The pinned C entry point returns a static NUL-terminated string.
        let version = unsafe {
            let get = sherpa
                .get::<unsafe extern "C" fn() -> *const c_char>(b"SherpaOnnxGetVersionStr\0")
                .map_err(|_| "The Sherpa sidecar has the wrong C API")?;
            let value = get();
            if value.is_null() || CStr::from_ptr(value).to_bytes() != b"1.13.8" {
                return Err("The Sherpa sidecar must be version 1.13.8".into());
            }
            ort.get::<unsafe extern "system" fn() -> *const ApiBase>(b"OrtGetApiBase\0")
                .ok()
                .and_then(|get| get().as_ref())
                .map(|base| (base.version)())
        };
        if !version.is_some_and(|ptr| {
            !ptr.is_null() && unsafe { CStr::from_ptr(ptr).to_bytes() == b"1.30.0" }
        }) {
            return Err("The ONNX Runtime sidecar must be version 1.30.0".into());
        }
        ort::init_from(&ort_path)
            .map_err(|_| "Cannot initialize ONNX Runtime")?
            .with_telemetry(false)
            .commit();
        Ok(Self {
            _sherpa: sherpa,
            _ort: ort,
        })
    }
}

// Only the documented first two entries of OrtApiBase are read.
#[repr(C)]
struct ApiBase {
    api: unsafe extern "system" fn(u32) -> *const std::ffi::c_void,
    version: unsafe extern "system" fn() -> *const c_char,
}
