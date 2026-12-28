//! Safe Rust API over the C engine in `c/src`.
//!
//! A [`Model`] maps one `.tstt` speech file: [`Model::transcribe`] decodes a whole recording, a [`Reader`] decodes
//! one window with its tokens, and a [`Stream`] decodes live audio in fixed chunks and returns only the new text of each
//! feed. Audio is 16 kHz mono `f32`.
//! A [`BertClassifier`] maps one `.vbrt` text classifier: [`BertClassifier::score`] returns the prompt-injection
//! probability of a text, one model shared by any number of threads. The model file carries its own tokenizer:
//! WordPiece for the MiniLM family, a SentencePiece unigram table with the tokenizer's precompiled charsmap for the
//! XLM-R family, or Metaspace BPE for multilingual ModernBERT.
//! A [`Vad`] loads one `.vvad` voice activity detector: a [`VadStream`] returns the speech probability of each
//! 10 ms of live audio.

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

pub mod d1;
pub mod d3;
pub mod decision;
pub mod resample;
#[cfg(not(any(target_os = "ios", target_os = "android")))]
pub mod speaker;

use std::alloc::{Layout, alloc, dealloc};
use std::ffi::{CStr, CString, c_char, c_int, c_long, c_void};
use std::fmt;
use std::ops::Range;
use std::path::Path;
use std::ptr::NonNull;
use std::sync::{Arc, Mutex, PoisonError};

// D1 and D3 may load the same libllama and register its backends.
static LLAMA_INIT: Mutex<()> = Mutex::new(());

/// Sample rate of all audio passed to the engine.
pub const SAMPLE_RATE: u32 = 16_000;
/// The samples of one second.
const SECOND: usize = 16_000;
/// Longest recording one [`Model::transcribe`] call accepts (one hour).
pub const MAX_SAMPLES: usize = 16_000 * 3_600;

#[repr(C)]
struct RawModel {
    _private: [u8; 0],
}

#[repr(C)]
struct RawState {
    _private: [u8; 0],
}

#[repr(C)]
struct RawStream {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn tstt_load(path: *const c_char) -> *mut RawModel;
    fn tstt_free(model: *mut RawModel);
    fn tstt_prefetch(model: *const RawModel) -> usize;
    fn tstt_panels_state(model: *const RawModel) -> c_int;
    fn tstt_panels_use(model: *mut RawModel, path: *const c_char) -> c_int;
    fn tstt_panels_write(model: *const RawModel, part: *const c_char, path: *const c_char)
    -> c_int;
    fn tstt_transcribe(
        model: *mut RawModel,
        audio: *const f32,
        n: c_int,
        out: *mut c_char,
        cap: usize,
    ) -> c_int;
    fn tstt_state_new(model: *const RawModel) -> *mut RawState;
    fn tstt_state_free(state: *mut RawState);
    fn tstt_state_set_threads(state: *mut RawState, n: c_int) -> c_int;
    fn tstt_state_set_language(state: *mut RawState, lang: *const c_char) -> c_int;
    fn tstt_state_prefer_software(state: *mut RawState, on: c_int) -> c_int;
    fn tstt_transcribe_auto(
        model: *const RawModel,
        state: *mut RawState,
        audio: *const f32,
        n: c_int,
        primary: RawOutput,
        latin: RawOutput,
    ) -> c_int;
    fn tstt_transcribe_chunked(
        model: *mut RawModel,
        audio: *const f32,
        n: c_int,
        max_chunk_s: f32,
        out: *mut c_char,
        cap: usize,
    ) -> c_int;
    fn tstt_split(
        audio: *const f32,
        n: c_int,
        max_chunk_s: f32,
        starts: *mut c_int,
        cap: c_int,
    ) -> c_int;
    fn tstt_set_threads(model: *mut RawModel, n: c_int) -> c_int;
    fn tstt_cores(fast: *mut c_int, all: *mut c_int, matrix: *mut c_int);
    fn tstt_info(model: *const RawModel) -> *const c_char;
    fn tstt_stream_new(
        model: *const RawModel,
        language: *const c_char,
        chunk_ms: c_int,
        threads: c_int,
    ) -> *mut RawStream;
    fn tstt_stream_decode(
        stream: *mut RawStream,
        pcm: *const f32,
        n: c_int,
        last: c_int,
        output: RawOutput,
    ) -> c_int;
    fn tstt_stream_copy(to: *mut RawStream, from: *const RawStream) -> c_int;
    fn tstt_stream_free(stream: *mut RawStream);
    fn tstt_wav_open(path: *const c_char, len: *mut c_int) -> *mut c_void;
    fn tstt_wav_read(wav: *mut c_void, start: c_int, count: c_int, out: *mut f32) -> c_int;
    fn tstt_wav_close(wav: *mut c_void);
}

/// Engine failure.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    /// The file is missing, unreadable or not a valid model.
    Load(String),
    /// The model rejected an option (unknown language or mode, bad chunk size, model without streaming).
    Option(&'static str),
    /// Audio longer than [`MAX_SAMPLES`] or with a non-finite sample.
    Audio(&'static str),
    /// The engine returned an error while decoding.
    Decode,
    /// The classifier could not score the text (out of memory, or the text is over 4 GiB).
    Score,
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Load(path) => write!(f, "cannot load speech model {path}"),
            Self::Option(what) => write!(f, "speech model rejected {what}"),
            Self::Audio(what) => write!(f, "invalid audio: {what}"),
            Self::Decode => f.write_str("speech decoding failed"),
            Self::Score => f.write_str("text scoring failed"),
        }
    }
}

impl std::error::Error for Error {}

struct Handle(NonNull<RawModel>);

// SAFETY: the C model is immutable after load except through the calls below, which take the Mutex.
unsafe impl Send for Handle {}

impl Drop for Handle {
    fn drop(&mut self) {
        // SAFETY: the pointer came from tstt_load and is freed once; streams hold an Arc to the Model.
        unsafe { tstt_free(self.0.as_ptr()) }
    }
}

struct Shared {
    handle: Mutex<Handle>,
    raw: NonNull<RawModel>,
}

// SAFETY: calls on `raw` without the lock use nothing that changes after the load.
unsafe impl Send for Shared {}
// SAFETY: see above; mutation of the default state goes through `handle`.
unsafe impl Sync for Shared {}

/// Splits a recording at its quietest pauses into chunks of at most `max_chunk_s` seconds (2 s or more).
pub fn split(samples: &[f32], max_chunk_s: f32) -> Result<Vec<Range<usize>>, Error> {
    let n = check(samples)?;
    if max_chunk_s.is_nan() || max_chunk_s < 2.0 {
        return Err(Error::Option("chunk length"));
    }
    let mut starts = vec![0; (samples.len() / 16_000).saturating_add(4)];
    let cap = c_int::try_from(starts.len()).map_err(|_| Error::Audio("too long"))?;
    // SAFETY: samples holds n finite floats; starts has cap slots.
    let count = unsafe { tstt_split(samples.as_ptr(), n, max_chunk_s, starts.as_mut_ptr(), cap) };
    let count = usize::try_from(count).map_err(|_| Error::Decode)?;
    if count > starts.len() {
        return Err(Error::Decode);
    }
    starts.truncate(count);
    let starts: Vec<usize> = starts
        .into_iter()
        .map(|s| usize::try_from(s).unwrap_or(0))
        .collect();
    let ends = starts.iter().skip(1).copied().chain([samples.len()]);
    Ok(starts
        .iter()
        .zip(ends)
        .map(|(&start, end)| start..end)
        .collect())
}

/// A seekable 16 kHz PCM16 or float32 WAV. Stereo frames are averaged to mono.
#[derive(Debug)]
pub struct Wav {
    handle: NonNull<c_void>,
    samples: usize,
    buffer: Vec<f32>,
}

// SAFETY: the handle has one owner, and the engine keeps nothing about its thread.
unsafe impl Send for Wav {}

impl Wav {
    pub fn open(path: &Path) -> Result<Self, Error> {
        let failed = || Error::Load(path.display().to_string());
        let path =
            CString::new(path.as_os_str().to_string_lossy().as_bytes()).map_err(|_| failed())?;
        let mut len = 0;
        // SAFETY: path is NUL-terminated and len is writable. Open returns a nonnegative frame count.
        let handle = NonNull::new(unsafe { tstt_wav_open(path.as_ptr(), &raw mut len) })
            .ok_or_else(failed)?;
        let mut wav = Self {
            handle,
            samples: 0,
            buffer: Vec::new(),
        };
        wav.samples = usize::try_from(len).map_err(|_| failed())?;
        Ok(wav)
    }

    pub fn sample_count(&self) -> usize {
        self.samples
    }

    /// The next read reuses the same buffer.
    pub fn read(&mut self, range: Range<usize>) -> Result<&[f32], Error> {
        if range.start > range.end || range.end > self.samples {
            return Err(Error::Audio("invalid WAV range"));
        }
        let int = |n| c_int::try_from(n).map_err(|_| Error::Audio("invalid WAV range"));
        let (start, count) = (int(range.start)?, int(range.len())?);
        self.buffer.resize(range.len(), 0.);
        // SAFETY: open bounded the sample count to INT_MAX. The exclusive handle writes range.len() floats.
        let status =
            unsafe { tstt_wav_read(self.handle.as_ptr(), start, count, self.buffer.as_mut_ptr()) };
        if status != 0 {
            return Err(Error::Audio("cannot read WAV samples"));
        }
        Ok(&self.buffer)
    }
}

impl Drop for Wav {
    fn drop(&mut self) {
        // SAFETY: this object owns the handle returned by tstt_wav_open.
        unsafe { tstt_wav_close(self.handle.as_ptr()) };
    }
}

pub fn read_wav(path: &Path) -> Result<Vec<f32>, Error> {
    let mut wav = Wav::open(path)?;
    wav.read(0..wav.sample_count())?;
    Ok(std::mem::take(&mut wav.buffer))
}

/// One non-blank prediction on the encoder clock. Multiple tokens can share a frame.
#[derive(Debug, PartialEq)]
pub struct TokenEmission {
    pub id: u32,
    /// UTF-8 bytes contributed to the reading, including any leading space.
    pub bytes: Range<usize>,
    /// Frame start relative to this window or stream, not the acoustic onset.
    pub time_ms: u64,
    /// Softmax score for this token, including blank and before any script bias.
    pub confidence: f32,
}

#[derive(Debug, Default, PartialEq)]
pub struct Reading {
    pub text: String,
    pub tokens: Vec<TokenEmission>,
    /// The token confidences of the reading that the software words replaced, else empty. The model did not choose these
    /// words, so `tokens` has low confidences there. These tell how well the sound fits the language.
    pub plain: Vec<f32>,
}

#[repr(C)]
struct RawOutput {
    text: *mut c_char,
    cap: usize,
    context: *mut c_void,
    emit: unsafe extern "C" fn(*mut c_void, c_int, usize, usize, u64, f32),
    plain: unsafe extern "C" fn(*mut c_void, f32),
}

impl Reading {
    fn output(&mut self, text: *mut c_char, cap: usize) -> RawOutput {
        RawOutput {
            text,
            cap,
            context: std::ptr::from_mut(self).cast(),
            emit: record_token,
            plain: record_plain,
        }
    }
}

unsafe extern "C" fn record_plain(context: *mut c_void, confidence: f32) {
    // SAFETY: context points to the Reading that made this output, for the length of the call.
    let reading = unsafe { &mut *context.cast::<Reading>() };
    reading.plain.push(confidence);
}

unsafe extern "C" fn record_token(
    context: *mut c_void,
    id: c_int,
    start: usize,
    end: usize,
    time_ms: u64,
    confidence: f32,
) {
    // SAFETY: the decoder invokes this synchronously with the unique Reading supplied for this pass.
    let reading = unsafe { &mut *context.cast::<Reading>() };
    let base = reading.text.len();
    reading.tokens.push(TokenEmission {
        id: id.cast_unsigned(),
        bytes: base.saturating_add(start)..base.saturating_add(end),
        time_ms,
        confidence,
    });
}

/// One loaded speech model. Clones share the mapped weights.
#[derive(Clone)]
pub struct Model(Arc<Shared>);

fn cstring(value: &str, what: &'static str) -> Result<CString, Error> {
    CString::new(value).map_err(|_| Error::Option(what))
}

fn check(samples: &[f32]) -> Result<c_int, Error> {
    if samples.len() > MAX_SAMPLES {
        return Err(Error::Audio("longer than one hour"));
    }
    if samples.iter().any(|s| !s.is_finite()) {
        return Err(Error::Audio("non-finite sample"));
    }
    c_int::try_from(samples.len()).map_err(|_| Error::Audio("too long"))
}

/// Calls an engine function that writes UTF-8 into a buffer and returns its length or -1.
fn text(mut call: impl FnMut(*mut c_char, usize) -> c_int) -> Result<String, Error> {
    let mut cap = 4096;
    loop {
        let mut buf = vec![0u8; cap];
        let n = call(buf.as_mut_ptr().cast(), cap);
        let n = usize::try_from(n).map_err(|_| Error::Decode)?;
        if n.saturating_add(1) < cap {
            buf.truncate(n);
            return Ok(String::from_utf8_lossy(&buf).into_owned());
        }
        cap = cap.saturating_mul(4);
        if cap > 64 << 20 {
            return Err(Error::Decode);
        }
    }
}

/// Physical cores of this computer.
#[derive(Clone, Copy, Debug)]
pub struct Cores {
    /// Cores of the fastest kind.
    pub fast: usize,
    /// Cores of every kind. 0 when the system does not tell.
    pub all: usize,
    /// The int8 products run on the matrix unit of an Apple chip, which several cores share.
    pub matrix: bool,
}

/// Counts the cores. This reads files on Linux, so keep the result.
#[must_use]
pub fn cores() -> Cores {
    let (mut fast, mut all, mut matrix) = (0, 0, 0);
    // SAFETY: the three pointers are valid during the call.
    unsafe { tstt_cores(&raw mut fast, &raw mut all, &raw mut matrix) };
    let count = |n: c_int| usize::try_from(n).unwrap_or(0);
    Cores {
        fast: count(fast),
        all: count(all),
        matrix: matrix != 0,
    }
}

impl Model {
    /// Maps and validates a `.tstt` file.
    pub fn open(path: &Path) -> Result<Self, Error> {
        Self::open_with(path, None)
    }

    /// Like [`Model::open`], with the packed weights that [`Model::write_panels`] left in `panels`. A file that is
    /// missing or belongs to another model or CPU changes nothing.
    pub fn open_with(path: &Path, panels: Option<&Path>) -> Result<Self, Error> {
        let shown = path.display().to_string();
        let c = CString::new(path.as_os_str().to_string_lossy().as_bytes())
            .map_err(|_| Error::Load(shown.clone()))?;
        // SAFETY: c is a valid NUL-terminated path.
        let raw = NonNull::new(unsafe { tstt_load(c.as_ptr()) }).ok_or(Error::Load(shown))?;
        if let Some(panels) =
            panels.and_then(|path| CString::new(path.as_os_str().to_string_lossy().as_bytes()).ok())
        {
            // SAFETY: nobody else has the model yet, and the path is a valid NUL-terminated string.
            unsafe { tstt_panels_use(raw.as_ptr(), panels.as_ptr()) };
        }
        Ok(Self(Arc::new(Shared {
            handle: Mutex::new(Handle(raw)),
            raw,
        })))
    }

    /// Reads the parts of the model file that are not in memory and returns how many bytes it read, at most the size
    /// of the file. Without it, the first reading of speech after a cold start waits for one page fault after another.
    ///
    /// It waits for the disk but not for the decoder: run it on a thread of its own with a clone of the model.
    /// Do not call it when the system is short of memory. It returns 0 when nothing is missing, when the disk fails,
    /// on Linux when the user neither owns the file nor may write it, and on Windows, where [`Model::open`] reads
    /// the whole file.
    pub fn prefetch(&self) -> usize {
        // SAFETY: the Arc keeps the model alive, and the call uses nothing that changes after the load.
        unsafe { tstt_prefetch(self.0.raw.as_ptr()) }
    }

    /// This CPU reads faster with packed weights, and the model has none.
    pub fn wants_panels(&self) -> bool {
        // SAFETY: the Arc keeps the model alive, and the call uses nothing that changes after the load.
        unsafe { tstt_panels_state(self.0.raw.as_ptr()) == 1 }
    }

    /// Writes the packed weights for the next [`Model::open_with`]. The file has the size of the model. It appears
    /// under `path` only when it is complete. False without room on the disk, or while another writer runs.
    pub fn write_panels(&self, path: &Path) -> bool {
        let name = |path: &Path| CString::new(path.as_os_str().to_string_lossy().as_bytes());
        let (Ok(part), Ok(path)) = (name(&path.with_extension("part")), name(path)) else {
            return false;
        };
        // SAFETY: the Arc keeps the model alive, the call reads only what stays the same after the load, and both
        // paths are valid NUL-terminated strings.
        unsafe { tstt_panels_write(self.0.raw.as_ptr(), part.as_ptr(), path.as_ptr()) == 0 }
    }

    fn with<T>(&self, f: impl FnOnce(*mut RawModel) -> T) -> T {
        let handle = self.0.handle.lock().unwrap_or_else(PoisonError::into_inner);
        f(handle.0.as_ptr())
    }

    /// Sets decoder threads for later calls and new streams.
    pub fn set_threads(&self, threads: usize) -> Result<(), Error> {
        let n = c_int::try_from(threads.clamp(1, 64)).unwrap_or(1);
        // SAFETY: valid model pointer under the lock.
        let rc = self.with(|m| unsafe { tstt_set_threads(m, n) });
        if rc < 0 {
            Err(Error::Option("thread count"))
        } else {
            Ok(())
        }
    }

    /// Human-readable model summary.
    #[must_use]
    pub fn info(&self) -> String {
        self.with(|m| {
            // SAFETY: m is a loaded model.
            let raw = unsafe { tstt_info(m) };
            // SAFETY: tstt_info returns a NUL-terminated string owned by the model.
            let info = unsafe { CStr::from_ptr(raw) };
            info.to_string_lossy().into_owned()
        })
    }

    /// Opens a reader with threads of its own.
    pub fn reader(&self, threads: usize) -> Result<Reader, Error> {
        // SAFETY: the clone in Reader keeps the model alive. The call reads only what never changes.
        let raw = unsafe { tstt_state_new(self.0.raw.as_ptr()) };
        let raw = NonNull::new(raw).ok_or(Error::Option("reader"))?;
        let model = self.clone();
        let mut reader = Reader { raw, model };
        reader.set_threads(threads);
        Ok(reader)
    }

    /// Transcribes a whole recording. Long audio is split at pauses into windows of `max_chunk_s` seconds.
    pub fn transcribe(&self, samples: &[f32], max_chunk_s: Option<f32>) -> Result<String, Error> {
        let n = check(samples)?;
        self.with(|m| {
            text(|out, cap| {
                max_chunk_s.map_or_else(
                    // SAFETY: samples holds n finite floats; out has cap bytes.
                    || unsafe { tstt_transcribe(m, samples.as_ptr(), n, out, cap) },
                    // SAFETY: as above.
                    |s| unsafe { tstt_transcribe_chunked(m, samples.as_ptr(), n, s, out, cap) },
                )
            })
        })
    }

    /// Starts a live stream that decodes `chunk_ms` (160, 320 or 640) at a time and detects the language. It does not
    /// wait for a reading.
    pub fn stream(&self, chunk_ms: u32, threads: usize) -> Result<Stream, Error> {
        self.stream_in(None, chunk_ms, threads)
    }

    /// Like [`Model::stream`], in a language of its own. `None` detects it.
    pub fn stream_in(
        &self,
        language: Option<&str>,
        chunk_ms: u32,
        threads: usize,
    ) -> Result<Stream, Error> {
        let code = cstring(language.unwrap_or("auto"), "language")?;
        let chunk = c_int::try_from(chunk_ms).map_err(|_| Error::Option("chunk size"))?;
        let threads = c_int::try_from(threads.clamp(1, 64)).unwrap_or(1);
        // SAFETY: the Arc in Stream keeps the model alive. With a language the call reads only what never changes.
        let raw = unsafe { tstt_stream_new(self.0.raw.as_ptr(), code.as_ptr(), chunk, threads) };
        let raw = NonNull::new(raw).ok_or(Error::Option("streaming or chunk size"))?;
        Ok(Stream {
            raw,
            _model: self.clone(),
            out: Reading::default(),
        })
    }
}

impl fmt::Debug for Model {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Model").field("raw", &self.0.raw).finish()
    }
}

/// Reads whole windows. A reader has its own threads, work memory and language, so several work beside each other on
/// one model.
#[derive(Debug)]
pub struct Reader {
    raw: NonNull<RawState>,
    model: Model,
}

// SAFETY: a reader is used by one owner at a time (`&mut self`); its model weights are immutable.
unsafe impl Send for Reader {}

impl Reader {
    /// Sets the threads for the next windows. The same number keeps the running ones.
    pub fn set_threads(&mut self, threads: usize) {
        let threads = c_int::try_from(threads.clamp(1, 64)).unwrap_or(1);
        // SAFETY: a valid state with one owner.
        unsafe { tstt_state_set_threads(self.raw.as_ptr(), threads) };
    }

    /// Decodes one window in `language` (`None` detects it). When the text has Cyrillic letters, the second reading of
    /// the same encoder rows prefers Latin letters. An absent or truncated alternative is empty.
    ///
    /// With `software`, the first reading prefers the words of software developers over others that sound the same:
    /// "zrób commit" and not "zrób co mit". The list is in `words.c`.
    pub fn read(
        &mut self,
        language: Option<&str>,
        samples: &[f32],
        software: bool,
    ) -> Result<(Reading, Reading), Error> {
        let code = cstring(language.unwrap_or("auto"), "language")?;
        // SAFETY: a valid state with one owner; the engine copies the code.
        if unsafe { tstt_state_set_language(self.raw.as_ptr(), code.as_ptr()) } < 0 {
            return Err(Error::Option("language"));
        }
        // SAFETY: as above.
        let rc = unsafe { tstt_state_prefer_software(self.raw.as_ptr(), c_int::from(software)) };
        if software && rc < 0 {
            return Err(Error::Option("software words"));
        }
        self.decode(samples)
    }

    fn decode(&mut self, samples: &[f32]) -> Result<(Reading, Reading), Error> {
        let n = check(samples)?;
        let mut primary = Reading::default();
        let mut latin = Reading::default();
        let mut alt = [0u8; 4096];
        primary.text = text(|out, cap| {
            // A larger text buffer repeats the entire decode.
            primary.tokens.clear();
            primary.plain.clear();
            latin.tokens.clear();
            // SAFETY: the state belongs to this model, and both readings and their disjoint buffers live for this
            // synchronous call.
            unsafe {
                tstt_transcribe_auto(
                    self.model.0.raw.as_ptr(),
                    self.raw.as_ptr(),
                    samples.as_ptr(),
                    n,
                    primary.output(out, cap),
                    latin.output(alt.as_mut_ptr().cast(), alt.len()),
                )
            }
        })?;
        latin.text = CStr::from_bytes_until_nul(&alt)
            .ok()
            .and_then(|s| s.to_str().ok())
            .unwrap_or_default()
            .to_owned();
        if latin.text.is_empty() {
            latin.tokens.clear();
        }
        Ok((primary, latin))
    }
}

impl Drop for Reader {
    fn drop(&mut self) {
        // SAFETY: raw came from tstt_state_new and is freed once, before the model.
        unsafe { tstt_state_free(self.raw.as_ptr()) }
    }
}

/// Live decoding state for one utterance stream.
pub struct Stream {
    raw: NonNull<RawStream>,
    _model: Model,
    out: Reading,
}

// SAFETY: a stream is used by one owner at a time (`&mut self`); its model weights are immutable.
unsafe impl Send for Stream {}

impl Stream {
    fn call(&mut self, samples: &[f32], last: bool) -> Result<(), Error> {
        let mut buf = [0u8; 4096];
        let previous = self.out.tokens.len();
        let count = c_int::try_from(samples.len()).map_err(|_| Error::Decode)?;
        // SAFETY: feed checks samples and limits each call to one second. The decoder
        // writes into buf and only borrows self.out during this call.
        let n = unsafe {
            tstt_stream_decode(
                self.raw.as_ptr(),
                samples.as_ptr(),
                count,
                c_int::from(last),
                self.out.output(buf.as_mut_ptr().cast(), buf.len()),
            )
        };
        let Some(text) = usize::try_from(n)
            .ok()
            .filter(|n| n.saturating_add(1) < buf.len())
            .and_then(|n| std::str::from_utf8(buf.get(..n)?).ok())
        else {
            self.out.tokens.truncate(previous);
            return Err(Error::Decode);
        };
        self.out.text.push_str(text);
        Ok(())
    }

    /// Feeds audio and returns only the new text. A stateful decoder cannot replay a full buffer.
    pub fn feed(&mut self, samples: &[f32]) -> Result<String, Error> {
        check(samples)?;
        let start = self.out.text.len();
        for part in samples.chunks(SECOND) {
            self.call(part, false)?;
        }
        Ok(self.out.text.get(start..).unwrap_or_default().to_owned())
    }

    /// Flushes buffered audio and returns the remaining text.
    pub fn finish(&mut self) -> Result<String, Error> {
        let start = self.out.text.len();
        self.call(&[], true)?;
        Ok(self.out.text.get(start..).unwrap_or_default().to_owned())
    }

    /// Reads the audio that still waits for a full chunk, on a copy in `scratch`. This stream does not change.
    /// Returns all text so far. Its end can differ from what the full chunk gives later.
    pub fn preview(&self, scratch: &mut Self) -> Result<String, Error> {
        // SAFETY: both streams are live and distinct; C checks that the model and chunk size match.
        if unsafe { tstt_stream_copy(scratch.raw.as_ptr(), self.raw.as_ptr()) } != 0 {
            return Err(Error::Option("preview stream"));
        }
        scratch.out = Reading::default();
        scratch.call(&[], true)?;
        Ok(format!("{}{}", self.out.text, scratch.out.text))
    }

    /// All text of this stream so far.
    #[must_use]
    pub fn text(&self) -> &str {
        &self.out.text
    }

    /// Emission offsets refer to the full stream text across all feeds.
    #[must_use]
    pub fn tokens(&self) -> &[TokenEmission] {
        &self.out.tokens
    }
}

impl Drop for Stream {
    fn drop(&mut self) {
        // SAFETY: raw came from tstt_stream_new and is freed once.
        unsafe { tstt_stream_free(self.raw.as_ptr()) }
    }
}

/// One loaded text classifier: a BERT-family encoder with its tokenizer with a classification head.
///
/// [`BertClassifier::score`] takes `&self`, so one loaded model serves any number of threads; the weights are read
/// in place and every call keeps its own scratch memory.
pub struct BertClassifier {
    raw: NonNull<RawBert>,
    _image: Option<Image>,
    bytes: usize,
}

#[repr(C)]
struct RawBert {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn vis_bert_load(path: *const c_char) -> *mut RawBert;
    fn vis_bert_load_from_memory(buf: *const c_void, size: usize) -> *mut RawBert;
    fn vis_bert_free(b: *mut RawBert);
    fn vis_bert_tokenize(
        b: *const RawBert,
        text: *const c_char,
        len: usize,
        ids: *mut c_int,
        cap: usize,
        spans: *mut u32,
    ) -> c_long;
    fn vis_bert_score_ex(
        b: *const RawBert,
        text: *const c_char,
        len: usize,
        prob: *mut f32,
        win_start: *mut usize,
        win_end: *mut usize,
        probs: *mut f32,
        cap: c_int,
    ) -> c_int;
    fn vis_bert_info(b: *const RawBert) -> *const c_char;
}

/// A model image, copied out of the caller's slice: the C engine reads the int8 weights in place, and a tensor read
/// is a cast, so the buffer is 64-byte aligned and stays alive as long as the model.
struct Image {
    ptr: NonNull<u8>,
    len: usize,
}

// SAFETY: an Image owns one allocation and never hands out a reference to it, so moving it or sharing the handle
// between threads is sound; the bytes behind it never change after load.
unsafe impl Send for Image {}
// SAFETY: see above.
unsafe impl Sync for Image {}

impl Image {
    fn copy(bytes: &[u8]) -> Option<Self> {
        let len = bytes.len().max(64);
        let layout = Layout::from_size_align(len, 64).ok()?;
        // SAFETY: the layout has a non-zero size, so alloc returns a block of len bytes or null.
        let ptr = NonNull::new(unsafe { alloc(layout) })?;
        // SAFETY: ptr holds len bytes, bytes is shorter.
        unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), ptr.as_ptr(), bytes.len()) };
        Some(Self { ptr, len })
    }
}

impl Drop for Image {
    fn drop(&mut self) {
        // SAFETY: the alignment is the one Image::copy allocated.
        let layout = unsafe { Layout::from_size_align_unchecked(self.len, 64) };
        // SAFETY: the pointer and the layout are the ones Image::copy allocated.
        unsafe { dealloc(self.ptr.as_ptr(), layout) }
    }
}

// SAFETY: the C model is immutable after load; a score call allocates its own state and frees it before it returns.
unsafe impl Send for BertClassifier {}
// SAFETY: see above.
unsafe impl Sync for BertClassifier {}

/// The verdict on one text.
#[derive(Debug, Clone, PartialEq)]
pub struct Score {
    /// Injection probability in `0.0..=1.0`: the highest window score of the text.
    pub prob: f32,
    /// Byte range of the window that produced it.
    pub window: Range<usize>,
}

impl BertClassifier {
    /// Copies a `.vbrt` image and loads it from memory (64-byte aligned internally).
    pub fn load(bytes: &[u8]) -> Result<Self, Error> {
        let image = Image::copy(bytes).ok_or(Error::Score)?;
        // SAFETY: the buffer is aligned and outlives the model (dropped after vis_bert_free).
        let raw = NonNull::new(unsafe {
            vis_bert_load_from_memory(image.ptr.as_ptr().cast(), bytes.len())
        })
        .ok_or_else(|| Error::Load("model image".to_string()))?;
        Ok(Self {
            raw,
            _image: Some(image),
            bytes: bytes.len(),
        })
    }

    /// Maps and validates a `.vbrt` file (the engine reads it into memory once).
    pub fn open(path: &Path) -> Result<Self, Error> {
        let shown = path.display().to_string();
        let c = CString::new(path.as_os_str().to_string_lossy().as_bytes())
            .map_err(|_| Error::Load(shown.clone()))?;
        // SAFETY: c is a valid NUL-terminated path.
        let raw = NonNull::new(unsafe { vis_bert_load(c.as_ptr()) }).ok_or(Error::Load(shown))?;
        let bytes = std::fs::metadata(path)
            .ok()
            .and_then(|m| usize::try_from(m.len()).ok())
            .unwrap_or(0);
        Ok(Self {
            raw,
            _image: None,
            bytes,
        })
    }

    /// Size in bytes of the loaded image: the model file itself, used in place.
    #[must_use]
    pub fn size(&self) -> usize {
        self.bytes
    }

    /// Token ids of `text` without `[CLS]`/`[SEP]` (add them yourself to build a window by hand).
    #[must_use]
    pub fn tokenize(&self, text: &str) -> Vec<u32> {
        let bytes = text.as_bytes();
        let cap = bytes.len().saturating_mul(3).saturating_add(3); // Metaspace with byte fallback
        let zero: c_int = 0;
        let mut ids = vec![zero; cap];
        // SAFETY: text is bytes.len() bytes; ids has cap slots; the tokenizer writes at most cap ids.
        let n = unsafe {
            vis_bert_tokenize(
                self.raw.as_ptr(),
                bytes.as_ptr().cast(),
                bytes.len(),
                ids.as_mut_ptr(),
                cap,
                std::ptr::null_mut(),
            )
        };
        let n = usize::try_from(n).unwrap_or(0).min(cap);
        ids.truncate(n);
        ids.into_iter()
            .map(|id| id.max(0).cast_unsigned())
            .collect()
    }

    /// Scores `text`: the highest window probability and the byte range of that window.
    pub fn score(&self, text: &str) -> Result<Score, Error> {
        let bytes = text.as_bytes();
        let mut prob = 0f32;
        let mut span = (0usize, 0usize);
        // SAFETY: text is bytes.len() bytes; on success the engine writes the probability and the window range.
        let rc = unsafe {
            vis_bert_score_ex(
                self.raw.as_ptr(),
                bytes.as_ptr().cast(),
                bytes.len(),
                &raw mut prob,
                &raw mut span.0,
                &raw mut span.1,
                std::ptr::null_mut(),
                0,
            )
        };
        if rc != 0 {
            return Err(Error::Score);
        }
        Ok(Score {
            prob,
            window: span.0..span.1,
        })
    }

    /// Human-readable model summary.
    #[must_use]
    pub fn info(&self) -> String {
        // SAFETY: raw is a loaded model.
        let ptr = unsafe { vis_bert_info(self.raw.as_ptr()) };
        // SAFETY: the engine keeps the string inside the model, alive as long as self.
        let info = unsafe { CStr::from_ptr(ptr) };
        info.to_string_lossy().into_owned()
    }
}

impl Drop for BertClassifier {
    fn drop(&mut self) {
        // SAFETY: raw came from a load call and is freed once; the image is dropped after this.
        unsafe { vis_bert_free(self.raw.as_ptr()) }
    }
}

impl fmt::Debug for BertClassifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("BertClassifier")
            .field("raw", &self.raw)
            .finish()
    }
}

/// Samples per voice activity frame: one probability per 10 ms.
pub const VAD_HOP: usize = 160;
/// Samples the first voice activity frame needs (25 ms).
pub const VAD_WINDOW: usize = 400;

#[repr(C)]
struct RawVad {
    _private: [u8; 0],
}

#[repr(C)]
struct RawVadStream {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn tstt_vad_load(path: *const c_char) -> *mut RawVad;
    fn tstt_vad_load_from_memory(buf: *const c_void, size: usize) -> *mut RawVad;
    fn tstt_vad_free(v: *mut RawVad);
    fn tstt_vad_info(v: *const RawVad) -> *const c_char;
    fn tstt_vad_stream_new(v: *const RawVad) -> *mut RawVadStream;
    fn tstt_vad_stream_reset(s: *mut RawVadStream);
    fn tstt_vad_stream_free(s: *mut RawVadStream);
    fn tstt_vad_frames(s: *const RawVadStream, n_samples: c_long) -> c_long;
    fn tstt_vad_feed(
        s: *mut RawVadStream,
        pcm: *const f32,
        n_samples: c_int,
        prob: *mut f32,
        cap: c_int,
    ) -> c_int;
}

struct VadModel {
    raw: NonNull<RawVad>,
    _image: Option<Image>,
}

// SAFETY: the C model is immutable after load; streams keep all mutable state.
unsafe impl Send for VadModel {}
// SAFETY: see above.
unsafe impl Sync for VadModel {}

impl Drop for VadModel {
    fn drop(&mut self) {
        // SAFETY: raw came from a load call and is freed once, after every stream (they hold an Arc).
        unsafe { tstt_vad_free(self.raw.as_ptr()) }
    }
}

/// One loaded voice activity detector (a `.vvad` file: FireRedVAD Stream-VAD, int8 weights).
///
/// Cheap to clone; any number of [`VadStream`]s share the weights.
#[derive(Clone)]
pub struct Vad(Arc<VadModel>);

impl Vad {
    /// Copies a `.vvad` image and loads it from memory.
    pub fn load(bytes: &[u8]) -> Result<Self, Error> {
        let image = Image::copy(bytes).ok_or_else(|| Error::Load("model image".to_string()))?;
        // SAFETY: the buffer is aligned and outlives the model (dropped after tstt_vad_free).
        let raw = NonNull::new(unsafe {
            tstt_vad_load_from_memory(image.ptr.as_ptr().cast(), bytes.len())
        })
        .ok_or_else(|| Error::Load("model image".to_string()))?;
        Ok(Self(Arc::new(VadModel {
            raw,
            _image: Some(image),
        })))
    }

    /// Reads and validates a `.vvad` file.
    pub fn open(path: &Path) -> Result<Self, Error> {
        let shown = path.display().to_string();
        let c = CString::new(path.as_os_str().to_string_lossy().as_bytes())
            .map_err(|_| Error::Load(shown.clone()))?;
        // SAFETY: c is a valid NUL-terminated path.
        let raw = NonNull::new(unsafe { tstt_vad_load(c.as_ptr()) }).ok_or(Error::Load(shown))?;
        Ok(Self(Arc::new(VadModel { raw, _image: None })))
    }

    /// A new stream at frame 0.
    pub fn stream(&self) -> Result<VadStream, Error> {
        // SAFETY: the model is loaded; the stream holds an Arc to it.
        let raw = NonNull::new(unsafe { tstt_vad_stream_new(self.0.raw.as_ptr()) })
            .ok_or(Error::Decode)?;
        Ok(VadStream {
            raw,
            _model: Arc::clone(&self.0),
        })
    }

    /// Human-readable model summary.
    #[must_use]
    pub fn info(&self) -> String {
        // SAFETY: raw is a loaded model.
        let ptr = unsafe { tstt_vad_info(self.0.raw.as_ptr()) };
        // SAFETY: the engine keeps the string inside the model, alive as long as self.
        unsafe { CStr::from_ptr(ptr) }
            .to_string_lossy()
            .into_owned()
    }
}

impl fmt::Debug for Vad {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Vad").field("raw", &self.0.raw).finish()
    }
}

/// Live voice activity over one audio stream: the speech probability of each 10 ms frame.
///
/// Frame `i` covers samples `160 i .. 160 i + 400` of everything fed since the last [`VadStream::reset`]. Its
/// probability does not depend on how the audio was split into feeds.
pub struct VadStream {
    raw: NonNull<RawVadStream>,
    _model: Arc<VadModel>,
}

// SAFETY: a stream owns its state and is used through &mut self only.
unsafe impl Send for VadStream {}

impl VadStream {
    /// Feeds 16 kHz samples and returns the probability of each frame they complete.
    pub fn feed(&mut self, samples: &[f32]) -> Result<Vec<f32>, Error> {
        if samples.iter().any(|v| !v.is_finite()) {
            return Err(Error::Audio("non-finite sample"));
        }
        let mut out = Vec::new();
        for part in samples.chunks(1 << 24) {
            let n = c_int::try_from(part.len()).map_err(|_| Error::Decode)?;
            // SAFETY: raw is a live stream; the count only reads its buffered sample count.
            let frames = unsafe { tstt_vad_frames(self.raw.as_ptr(), c_long::from(n)) };
            let frames = usize::try_from(frames).map_err(|_| Error::Decode)?;
            let cap = c_int::try_from(frames).map_err(|_| Error::Decode)?;
            let start = out.len();
            out.resize(start.checked_add(frames).ok_or(Error::Decode)?, 0.0);
            let room = out.get_mut(start..).ok_or(Error::Decode)?;
            // SAFETY: part has n samples; room holds the frames counted above.
            let got = unsafe {
                tstt_vad_feed(self.raw.as_ptr(), part.as_ptr(), n, room.as_mut_ptr(), cap)
            };
            if got != cap {
                return Err(Error::Decode);
            }
        }
        Ok(out)
    }

    /// Forgets all audio: the next sample starts frame 0.
    pub fn reset(&mut self) {
        // SAFETY: raw is a live stream.
        unsafe { tstt_vad_stream_reset(self.raw.as_ptr()) }
    }
}

impl Drop for VadStream {
    fn drop(&mut self) {
        // SAFETY: raw came from tstt_vad_stream_new and is freed once, before the model (the Arc).
        unsafe { tstt_vad_stream_free(self.raw.as_ptr()) }
    }
}

impl fmt::Debug for VadStream {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("VadStream").field("raw", &self.raw).finish()
    }
}

impl fmt::Debug for Stream {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Stream")
            .field("chars", &self.out.text.len())
            .finish()
    }
}

#[cfg(test)]
mod kernel_tests;
#[cfg(test)]
mod prefetch_tests;
#[cfg(test)]
mod tests;
