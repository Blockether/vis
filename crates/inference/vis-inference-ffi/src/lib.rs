//! Open the release-owned libraries by absolute path. No link-time runtime.

mod decision;
mod graph;
pub use decision::{DecisionRow, DecisionSession, Heads};
mod qwen;
pub use qwen::{Qwen, QwenChunk, QwenReference};

use libloading::Library;
use std::{
    ffi::{CStr, c_char},
    path::Path,
};

#[cfg(target_os = "macos")]
const ORT: &str = "libonnxruntime.dylib";
#[cfg(target_os = "windows")]
const ORT: &str = "onnxruntime.dll";
#[cfg(all(unix, not(target_os = "macos")))]
const ORT: &str = "libonnxruntime.so";

/// The backend is shared by the batch worker and the direct ORT runner.
#[derive(Debug)]
pub struct Runtime {
    _ort: Library,
}

fn open(path: &Path) -> Result<Library, String> {
    if !path.is_absolute() || !path.is_file() {
        return Err("The inference sidecar is missing".into());
    }
    #[cfg(unix)]
    {
        // The library comes from the release directory. Resolve dependencies now.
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
    /// Check the runtime version before exposing a model port.
    pub fn load(dir: &Path) -> Result<Self, String> {
        let ort_path = dir.join(ORT);
        let ort = open(&ort_path)?;
        // The pinned C entry point returns a static NUL-terminated string.
        let version = unsafe {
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
        Ok(Self { _ort: ort })
    }
}

// Only the documented first two entries of OrtApiBase are read.
#[repr(C)]
struct ApiBase {
    api: unsafe extern "system" fn(u32) -> *const std::ffi::c_void,
    version: unsafe extern "system" fn() -> *const c_char,
}
