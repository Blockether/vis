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

use std::{
    ffi::{CStr, CString, c_char, c_void},
    path::Path,
    ptr, slice,
    sync::{
        Arc, Mutex, MutexGuard,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use vis_inference::transcription::{
    self, ErrorCode, Event, Failure, Recording, Transcript, error, line,
};
use vis_inference::{Dictation, Transcriber};
use vis_inference_c::Wav;

struct Handle {
    model: Arc<Transcriber>,
    /// Locked during a call. It has the open dictation.
    running: Mutex<Option<Dictation>>,
    cancelled: AtomicBool,
}

type Progress = Option<extern "C" fn(*mut c_void, u32)>;
type Reply = Result<Event, Failure>;

fn reply(f: impl FnOnce() -> Reply) -> *mut c_char {
    let reply = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f))
        .unwrap_or_else(|_| Err(error(ErrorCode::Internal, "Internal transcription error")));
    // JSON escapes NUL, so this is never the empty default.
    CString::new(line(reply)).unwrap_or_default().into_raw()
}

/// # Safety
/// Keep the NUL-terminated input valid for the lifetime of the returned borrow.
unsafe fn string<'a>(s: *const c_char) -> Result<&'a str, Failure> {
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
        ErrorCode::InvalidArguments,
        "Expected a nonempty UTF-8 string",
    ))
}

/// # Safety
/// A `samples` that is not null has `count` initialized floats for the lifetime of the returned borrow.
unsafe fn floats<'a>(samples: *const f32, count: usize) -> Result<&'a [f32], Failure> {
    if samples.is_null()
        || !samples.is_aligned()
        || !(1..=vis_inference_c::MAX_SAMPLES).contains(&count)
    {
        return Err(error(
            ErrorCode::InvalidPcm,
            "Expected up to one hour of mono float32 PCM",
        ));
    }
    // SAFETY: the pointer is aligned and not null, and the caller keeps count floats alive.
    let pcm = unsafe { slice::from_raw_parts(samples, count) };
    if !pcm.iter().all(|v| v.is_finite()) {
        return Err(error(ErrorCode::InvalidPcm, "Non-finite PCM sample"));
    }
    Ok(pcm)
}

fn no_dictation() -> Failure {
    error(ErrorCode::InvalidArguments, "No dictation is open")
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
            return Err(error(ErrorCode::InvalidArguments, "Missing output pointer"));
        }
        // SAFETY: `out` is not null and the caller owns the slot. It may be uninitialized.
        unsafe { out.write(ptr::null_mut()) };
        // SAFETY: the caller keeps `dir` valid until this call returns.
        let dir = Path::new(unsafe { string(dir)? });
        transcription::verify(dir)?;
        let model = Transcriber::open(dir).map_err(|e| error(ErrorCode::ModelLoadFailed, e))?;
        let handle = Box::new(Handle {
            model: Arc::new(model),
            running: Mutex::default(),
            cancelled: AtomicBool::new(false),
        });
        // SAFETY: as above. The caller now owns the handle.
        unsafe { out.write(Box::into_raw(handle)) };
        Ok(Event::Ready)
    })
}

/// # Safety
/// `handle` is null or comes from `vis_transcribe_open` and stays open for the lifetime of the returned borrow.
unsafe fn enter<'a>(
    handle: *const Handle,
) -> Result<(&'a Handle, MutexGuard<'a, Option<Dictation>>), Failure> {
    // SAFETY: the caller gives null or an open handle.
    let handle = unsafe { handle.as_ref() }
        .ok_or_else(|| error(ErrorCode::InvalidArguments, "Missing transcriber"))?;
    let running = handle
        .running
        .try_lock()
        .map_err(|_| error(ErrorCode::Busy, "Transcriber is busy"))?;
    Ok((handle, running))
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
    // SAFETY: the caller keeps the handle open during the call.
    let (handle, dictation) = unsafe { enter(handle)? };
    if dictation.is_some() {
        return Err(error(ErrorCode::Busy, "A dictation is open"));
    }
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
        return Err(error(ErrorCode::Cancelled, "Transcription cancelled"));
    }
    let mut result = result.map_err(|e| error(ErrorCode::TranscriptionFailed, e))?;
    let text = std::mem::take(&mut result.text);
    let mut transcript = Transcript::default();
    transcript.append(0, result);
    report(100);
    Ok(transcript.into_event(Some(text)))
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
                    ErrorCode::InvalidWav,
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
        // SAFETY: the caller keeps count initialized floats alive until return.
        let pcm = unsafe { floats(samples, count)? };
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
unsafe extern "C" fn vis_transcribe_live_start(
    handle: *const Handle,
    language: *const c_char,
    mode: *const c_char,
    silence_ms: u32,
) -> *mut c_char {
    reply(|| {
        // SAFETY: the caller keeps the handle open during the call.
        let (handle, mut dictation) = unsafe { enter(handle)? };
        // SAFETY: the caller keeps both strings valid during the call.
        let language = transcription::language(unsafe { string(language)? })?;
        // SAFETY: as above.
        let mode = transcription::mode(unsafe { string(mode)? })?;
        let silence = (silence_ms > 0).then(|| Duration::from_millis(silence_ms.into()));
        // An abandoned dictation ends here.
        *dictation = None;
        *dictation = Some(
            Dictation::open(Arc::clone(&handle.model), language, mode, silence)
                .map_err(|e| error(ErrorCode::TranscriptionFailed, e))?,
        );
        Ok(Event::Ready)
    })
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_live_feed(
    handle: *const Handle,
    samples: *const f32,
    count: usize,
) -> *mut c_char {
    reply(|| {
        // SAFETY: the caller keeps the handle open during the call.
        let (_, mut dictation) = unsafe { enter(handle)? };
        let dictation = dictation.as_mut().ok_or_else(no_dictation)?;
        // SAFETY: the caller keeps count initialized floats alive until return.
        let pcm = unsafe { floats(samples, count)? };
        dictation
            .push(pcm)
            .map_err(|e| error(ErrorCode::TranscriptionFailed, e))
    })
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_live_finish(handle: *const Handle) -> *mut c_char {
    reply(|| {
        // SAFETY: the caller keeps the handle open during the call.
        let (_, mut dictation) = unsafe { enter(handle)? };
        let dictation = dictation.take().ok_or_else(no_dictation)?;
        dictation
            .finish()
            .map_err(|e| error(ErrorCode::TranscriptionFailed, e))
    })
}

#[unsafe(no_mangle)]
unsafe extern "C" fn vis_transcribe_live_cancel(handle: *const Handle) {
    // SAFETY: the caller keeps the handle open during the call.
    if let Ok((_, mut dictation)) = unsafe { enter(handle) } {
        *dictation = None;
    }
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
    use serde_json::Value;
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
