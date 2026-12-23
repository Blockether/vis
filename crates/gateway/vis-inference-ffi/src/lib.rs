//! Blocking C ABI. The caller owns the worker thread and the lifetime of each handle.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use serde_json::{Value, json};
use std::{
    ffi::{CStr, CString, c_char, c_void},
    path::Path,
    ptr, slice,
    sync::{
        Mutex,
        atomic::{AtomicBool, Ordering},
    },
};
use vis_inference::Transcriber;
use vis_inference::transcription::{self, Recording, Transcript, error};
use vis_inference_c::Wav;

struct Handle {
    model: Transcriber,
    running: Mutex<()>,
    cancelled: AtomicBool,
}

type Progress = Option<extern "C" fn(*mut c_void, u32)>;
type Reply = Result<Value, Value>;

fn reply(f: impl FnOnce() -> Reply) -> *mut c_char {
    let value = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f))
        .unwrap_or_else(|_| Err(error("internal", "Internal transcription error")))
        .unwrap_or_else(|e| e);
    // JSON escapes NUL, so this is never the empty default.
    CString::new(value.to_string())
        .unwrap_or_default()
        .into_raw()
}

/// # Safety
/// Keep the NUL-terminated input valid for the lifetime of the returned borrow.
unsafe fn string<'a>(s: *const c_char) -> Result<&'a str, Value> {
    if !s.is_null() {
        // SAFETY: the pointer is not null, and the caller gives a NUL-terminated string.
        let text = unsafe { CStr::from_ptr(s) };
        if let Ok(text) = text.to_str()
            && !text.is_empty()
        {
            return Ok(text);
        }
    }
    Err(error(
        "invalid_arguments",
        "Expected a nonempty UTF-8 string",
    ))
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_status(dir: *const c_char) -> *mut c_char {
    // SAFETY: the caller keeps `dir` valid until this call returns.
    reply(|| Ok(transcription::status(Path::new(unsafe { string(dir)? }))))
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_open(dir: *const c_char, out: *mut *mut Handle) -> *mut c_char {
    reply(|| {
        if out.is_null() {
            return Err(error("invalid_arguments", "Missing output pointer"));
        }
        // SAFETY: `out` is not null and the caller owns the slot. It may be uninitialized.
        unsafe { out.write(ptr::null_mut()) };
        // SAFETY: the caller keeps `dir` valid until this call returns.
        let dir = Path::new(unsafe { string(dir)? });
        transcription::verify(dir)?;
        let model = Transcriber::open(dir).map_err(|e| error("model_load_failed", &e))?;
        let handle = Box::new(Handle {
            model,
            running: Mutex::new(()),
            cancelled: AtomicBool::new(false),
        });
        // SAFETY: as above. The caller now owns the handle.
        unsafe { out.write(Box::into_raw(handle)) };
        Ok(json!({"event":"ready"}))
    })
}

/// # Safety
/// `handle` is null or comes from `vis_transcribe_open` and stays open during the call.
/// `language` and `mode` are null or NUL-terminated strings that stay valid as long.
unsafe fn run(
    handle: *const Handle,
    recording: Recording<'_>,
    language: *const c_char,
    mode: *const c_char,
    progress: Progress,
    context: *mut c_void,
) -> Reply {
    // SAFETY: the caller gives null or an open handle.
    let handle = unsafe { handle.as_ref() }
        .ok_or_else(|| error("invalid_arguments", "Missing transcriber"))?;
    let _guard = handle
        .running
        .try_lock()
        .map_err(|_| error("busy", "Transcriber is busy"))?;
    // SAFETY: the caller keeps both strings valid during the call.
    let language = transcription::language(unsafe { string(language)? })?;
    // SAFETY: as above.
    let mode = transcription::mode(unsafe { string(mode)? })?;
    let mut report = |percent| {
        if let Some(callback) = progress {
            callback(context, percent)
        }
    };
    handle.cancelled.store(false, Ordering::Relaxed);
    report(0);
    let result = handle.model.transcribe_recording(
        recording.cancellable(&handle.cancelled),
        language,
        mode,
        &mut report,
    );
    if handle.cancelled.load(Ordering::Relaxed) {
        return Err(error("cancelled", "Transcription cancelled"));
    }
    let mut result = result.map_err(|e| error("transcription_failed", &e))?;
    let text = std::mem::take(&mut result.text);
    let mut transcript = Transcript::default();
    transcript.append(0, result);
    let mut output = transcript.into_json();
    if let Some(output) = output.as_object_mut() {
        output.insert("text".into(), Value::String(text));
    }
    report(100);
    Ok(output)
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_wav(
    handle: *const Handle,
    path: *const c_char,
    language: *const c_char,
    mode: *const c_char,
    progress: Progress,
    context: *mut c_void,
) -> *mut c_char {
    reply(|| {
        // SAFETY: the caller keeps `path` valid until this call returns.
        let path = Path::new(unsafe { string(path)? });
        let file = Wav::open(path)
            .ok()
            .filter(|w| w.sample_count() > 0)
            .ok_or_else(|| {
                error(
                    "invalid_wav",
                    "Expected nonempty 16 kHz PCM16 or float32 WAV",
                )
            })?;
        // SAFETY: this function has the same contract as `run`.
        unsafe {
            run(
                handle,
                Recording::wav(file),
                language,
                mode,
                progress,
                context,
            )
        }
    })
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_pcm(
    handle: *const Handle,
    samples: *const f32,
    count: usize,
    language: *const c_char,
    mode: *const c_char,
    progress: Progress,
    context: *mut c_void,
) -> *mut c_char {
    reply(|| {
        if samples.is_null()
            || !samples.is_aligned()
            || !(1..=vis_inference_c::MAX_SAMPLES).contains(&count)
        {
            return Err(error(
                "invalid_pcm",
                "Expected up to one hour of mono float32 PCM",
            ));
        }
        // SAFETY: the caller keeps count initialized floats alive until return.
        let pcm = unsafe { slice::from_raw_parts(samples, count) };
        if !pcm.iter().all(|v| v.is_finite()) {
            return Err(error("invalid_pcm", "Non-finite PCM sample"));
        }
        // SAFETY: this function has the same contract as `run`.
        unsafe {
            run(
                handle,
                Recording::pcm(pcm),
                language,
                mode,
                progress,
                context,
            )
        }
    })
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_cancel(handle: *const Handle) {
    // SAFETY: the caller gives null or an open handle.
    if let Some(handle) = unsafe { handle.as_ref() } {
        handle.cancelled.store(true, Ordering::Relaxed);
    }
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_close(handle: *mut Handle) {
    if !handle.is_null() {
        // SAFETY: the handle comes from `vis_transcribe_open`, and the caller closes it once.
        drop(unsafe { Box::from_raw(handle) });
    }
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_free(json: *mut c_char) {
    if !json.is_null() {
        // SAFETY: the string comes from `reply`, and the caller frees it once.
        drop(unsafe { CString::from_raw(json) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    fn take(reply: *mut c_char) -> Value {
        // The FFI returns a fresh string for each call.
        let text = unsafe { CString::from_raw(reply) };
        serde_json::from_slice(text.as_bytes()).unwrap()
    }

    #[test]
    fn altered_license_blocks_status_and_open() {
        let root = std::env::temp_dir().join(format!("vis-ffi-notice-{}", std::process::id()));
        fs::create_dir(&root).unwrap();
        let dir = CString::new(root.to_str().unwrap()).unwrap();
        let models: Value =
            serde_json::from_str(include_str!("../../vis-inference/speech-manifest.json")).unwrap();
        let vad = models
            .as_array()
            .unwrap()
            .iter()
            .find(|m| m["engine"] == "fireredvad")
            .unwrap();
        let path = root.join(vad["install-dir"].as_str().unwrap());
        fs::create_dir(&path).unwrap();
        for entry in vad["sources"][0]["files"].as_array().unwrap() {
            fs::File::create(path.join(entry["path"].as_str().unwrap()))
                .unwrap()
                .set_len(entry["bytes"].as_u64().unwrap())
                .unwrap();
        }
        let mut handle = ptr::dangling_mut();
        // The directory string and output slot live through both calls.
        let status = take(unsafe { vis_transcribe_status(dir.as_ptr()) });
        let error = take(unsafe { vis_transcribe_open(dir.as_ptr(), &raw mut handle) });
        fs::remove_dir_all(root).unwrap();
        assert_eq!(status["vad_model_installed"], false);
        assert_eq!(error["code"], "model_corrupt");
        assert!(handle.is_null());
    }
}
