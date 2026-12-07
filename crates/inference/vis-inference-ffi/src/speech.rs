//! Sherpa batch calls. The caller runs these calls off the gateway thread.
use crate::{Runtime, abi::*};
use std::{
    ffi::{CStr, CString, c_char, c_void},
    path::Path,
    slice,
};

struct Owned<T> {
    ptr: *const T,
    destroy: unsafe extern "C" fn(*const T),
}

impl<T> Owned<T> {
    fn new(ptr: *const T, destroy: unsafe extern "C" fn(*const T)) -> Result<Self, String> {
        if ptr.is_null() {
            Err("Sherpa could not read the audio or load the model".into())
        } else {
            Ok(Self { ptr, destroy })
        }
    }
}

impl<T> Drop for Owned<T> {
    fn drop(&mut self) {
        // SAFETY: each pointer is valid until its matching Sherpa destroy call.
        unsafe { (self.destroy)(self.ptr) };
    }
}

macro_rules! symbol {
    ($self:expr, $name:ident, $ty:ty) => {{
        // SAFETY: the prototype comes from the same pinned header as the records.
        unsafe {
            *$self
                ._sherpa
                .get::<$ty>(concat!(stringify!($name), "\0").as_bytes())
                .map_err(|_| "A Sherpa entry point is not available")?
        }
    }};
}

type PcmSink<'a> = &'a mut dyn FnMut(&[f32]) -> bool;
type Opaque = c_void;

fn path(dir: &Path, file: &str) -> Result<CString, String> {
    let full = dir.join(file);
    if !(if file == "espeak-ng-data" {
        full.is_dir()
    } else {
        full.is_file()
    }) {
        return Err("A required model file is missing".into());
    }
    CString::new(full.to_str().ok_or("The model path must be UTF-8")?)
        .map_err(|_| "The model path contains NUL".into())
}

fn threads() -> i32 {
    std::thread::available_parallelism().map_or(1, |n| n.get().min(4) as i32)
}

/// One decoded chunk and its offset in the recording.
#[derive(Debug)]
pub struct Chunk {
    pub offset: f64,
    pub json: String,
}

fn duration(samples: usize, rate: i32) -> Result<usize, String> {
    let rate = usize::try_from(rate).map_err(|_| "Invalid WAV sample rate")?;
    if rate == 0 || samples < rate {
        return Err("Audio is too short to transcribe (minimum 1 second)".into());
    }
    Ok(rate)
}

/// A loaded Parakeet recognizer. Keep it to skip the model load on the next
/// request. Drop it before the `Runtime` that opened it.
pub struct Recognizer {
    model: Owned<Opaque>,
    // Sherpa can keep pointers into the configuration strings.
    _paths: [CString; 4],
}

/// A loaded Piper or Pocket voice model. Drop it before its `Runtime`.
pub struct Voice {
    tts: Owned<Opaque>,
    _paths: Vec<CString>,
}

#[expect(
    clippy::non_send_fields_in_send_ty,
    reason = "a lock serializes each handle"
)]
// SAFETY: Sherpa handles have no thread affinity. The caller keeps each handle
// behind a lock, so one thread at a time uses it.
unsafe impl Send for Recognizer {}
#[expect(
    clippy::non_send_fields_in_send_ty,
    reason = "a lock serializes each handle"
)]
// SAFETY: as for `Recognizer`.
unsafe impl Send for Voice {}

impl std::fmt::Debug for Recognizer {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Recognizer").finish_non_exhaustive()
    }
}

impl std::fmt::Debug for Voice {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Voice").finish_non_exhaustive()
    }
}

impl Runtime {
    /// Load the pinned Parakeet TDT transducer.
    pub fn open_recognizer(&self, dir: &Path) -> Result<Recognizer, String> {
        let encoder = path(dir, "encoder.int8.onnx")?;
        let decoder = path(dir, "decoder.int8.onnx")?;
        let joiner = path(dir, "joiner.int8.onnx")?;
        let tokens = path(dir, "tokens.txt")?;
        let config = OfflineRecognizerConfig {
            feat_config: FeatureConfig {
                sample_rate: 16000,
                feature_dim: 80,
            },
            model_config: OfflineModelConfig {
                transducer: OfflineTransducerModelConfig {
                    encoder: encoder.as_ptr(),
                    decoder: decoder.as_ptr(),
                    joiner: joiner.as_ptr(),
                },
                tokens: tokens.as_ptr(),
                num_threads: threads(),
                provider: c"cpu".as_ptr(),
                model_type: c"nemo_transducer".as_ptr(),
                ..Default::default()
            },
            decoding_method: c"greedy_search".as_ptr(),
            max_active_paths: 4,
            hotwords_score: 1.5,
            ..Default::default()
        };
        let create = symbol!(
            self,
            SherpaOnnxCreateOfflineRecognizer,
            unsafe extern "C" fn(*const OfflineRecognizerConfig) -> *const Opaque
        );
        let destroy = symbol!(
            self,
            SherpaOnnxDestroyOfflineRecognizer,
            unsafe extern "C" fn(*const Opaque)
        );
        // SAFETY: the configuration strings move into the handle and outlive the recognizer.
        let model = Owned::new(unsafe { create(&config) }, destroy)?;
        Ok(Recognizer {
            model,
            _paths: [encoder, decoder, joiner, tokens],
        })
    }

    /// Run a loaded recognizer and report consumed audio.
    pub fn transcribe(
        &self,
        recognizer: &Recognizer,
        rate: u32,
        pcm: &[f32],
        mut progress: impl FnMut(u32),
    ) -> Result<Vec<Chunk>, String> {
        let sample_rate = i32::try_from(rate).map_err(|_| "Invalid PCM sample rate")?;
        let samples = pcm.len();
        let rate = duration(samples, sample_rate)?;
        let stream = symbol!(
            self,
            SherpaOnnxCreateOfflineStream,
            unsafe extern "C" fn(*const Opaque) -> *const Opaque
        );
        let close = symbol!(
            self,
            SherpaOnnxDestroyOfflineStream,
            unsafe extern "C" fn(*const Opaque)
        );
        let accept = symbol!(
            self,
            SherpaOnnxAcceptWaveformOffline,
            unsafe extern "C" fn(*const Opaque, i32, *const f32, i32)
        );
        let decode = symbol!(
            self,
            SherpaOnnxDecodeOfflineStream,
            unsafe extern "C" fn(*const Opaque, *const Opaque)
        );
        let result = symbol!(
            self,
            SherpaOnnxGetOfflineStreamResultAsJson,
            unsafe extern "C" fn(*const Opaque) -> *const c_char
        );
        let free = symbol!(
            self,
            SherpaOnnxDestroyOfflineStreamResultJson,
            unsafe extern "C" fn(*const c_char)
        );
        let recognizer = &recognizer.model;
        let mut out = Vec::new();
        let mut start = 0;
        while start < samples {
            let end = (start + rate * 20).min(samples);
            let end = if samples - end < rate { samples } else { end };
            // Every range fits the input sample buffer. All objects have matching destructors.
            let json = unsafe {
                let decoder = Owned::new(stream(recognizer.ptr), close)?;
                accept(
                    decoder.ptr,
                    sample_rate,
                    pcm[start..end].as_ptr(),
                    (end - start) as i32,
                );
                decode(recognizer.ptr, decoder.ptr);
                let json = Owned::new(result(decoder.ptr), free)?;
                CStr::from_ptr(json.ptr).to_string_lossy().into_owned()
            };
            out.push(Chunk {
                offset: start as f64 / rate as f64,
                json,
            });
            start = end;
            progress(((100 * end as u64) / samples as u64) as u32);
        }
        Ok(out)
    }

    /// Load a Piper voice with its eSpeak data.
    pub fn open_piper(&self, dir: &Path, model_file: &str, espeak: &Path) -> Result<Voice, String> {
        let model = path(dir, model_file)?;
        let tokens = path(dir, "tokens.txt")?;
        if !espeak.join("phontab").is_file() {
            return Err("eSpeak data is not installed".into());
        }
        let data = CString::new(espeak.to_str().ok_or("The eSpeak path must be UTF-8")?)
            .map_err(|_| "The eSpeak path contains NUL")?;
        let config = OfflineTtsConfig {
            model: OfflineTtsModelConfig {
                vits: OfflineTtsVitsModelConfig {
                    model: model.as_ptr(),
                    tokens: tokens.as_ptr(),
                    data_dir: data.as_ptr(),
                    noise_scale: 0.667,
                    noise_scale_w: 0.8,
                    length_scale: 1.0,
                    ..Default::default()
                },
                num_threads: threads(),
                provider: c"cpu".as_ptr(),
                ..Default::default()
            },
            max_num_sentences: 1,
            silence_scale: 0.2,
            ..Default::default()
        };
        self.open_tts(&config, vec![model, tokens, data])
    }

    /// Generate Piper audio with a loaded voice.
    pub fn piper(&self, voice: &Voice, text: &str) -> Result<(u32, Vec<f32>), String> {
        self.generate(
            voice,
            &GenerationConfig {
                silence_scale: 0.2,
                speed: 1.0,
                ..Default::default()
            },
            text,
            None,
        )
    }

    /// Load the pinned Pocket model.
    pub fn open_pocket(&self, dir: &Path) -> Result<Voice, String> {
        let flow = path(dir, "lm_flow.int8.onnx")?;
        let main = path(dir, "lm_main.int8.onnx")?;
        let encoder = path(dir, "encoder.onnx")?;
        let decoder = path(dir, "decoder.int8.onnx")?;
        let conditioner = path(dir, "text_conditioner.onnx")?;
        let vocab = path(dir, "vocab.json")?;
        let scores = path(dir, "token_scores.json")?;
        let config = OfflineTtsConfig {
            model: OfflineTtsModelConfig {
                pocket: OfflineTtsPocketModelConfig {
                    lm_flow: flow.as_ptr(),
                    lm_main: main.as_ptr(),
                    encoder: encoder.as_ptr(),
                    decoder: decoder.as_ptr(),
                    text_conditioner: conditioner.as_ptr(),
                    vocab_json: vocab.as_ptr(),
                    token_scores_json: scores.as_ptr(),
                    voice_embedding_cache_capacity: 1,
                },
                num_threads: threads(),
                provider: c"cpu".as_ptr(),
                ..Default::default()
            },
            max_num_sentences: 1,
            silence_scale: 0.2,
            ..Default::default()
        };
        self.open_tts(
            &config,
            vec![flow, main, encoder, decoder, conditioner, vocab, scores],
        )
    }

    /// Generate Pocket audio from a reference recording and its text.
    pub fn pocket(
        &self,
        voice: &Voice,
        pcm: (u32, &[f32]),
        reference: &str,
        text: &str,
    ) -> Result<(u32, Vec<f32>), String> {
        self.pocket_with(voice, pcm, reference, text, None)
    }

    /// Deliver finite PCM chunks from the synchronous Sherpa callback.
    pub fn pocket_stream(
        &self,
        voice: &Voice,
        pcm: (u32, &[f32]),
        reference: &str,
        text: &str,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let (rate, _) = self.pocket_with(voice, pcm, reference, text, Some(sink))?;
        if rate != 24_000 {
            return Err("The Pocket voice must generate 24 kHz audio".into());
        }
        Ok(())
    }

    fn pocket_with(
        &self,
        voice: &Voice,
        pcm: (u32, &[f32]),
        reference: &str,
        text: &str,
        sink: Option<PcmSink<'_>>,
    ) -> Result<(u32, Vec<f32>), String> {
        let reference_sample_rate =
            i32::try_from(pcm.0).map_err(|_| "Invalid reference sample rate")?;
        let reference_audio_len =
            i32::try_from(pcm.1.len()).map_err(|_| "The reference audio is too large")?;
        if reference_sample_rate <= 0 || reference_audio_len <= 0 {
            return Err("The reference audio is empty".into());
        }
        let reference = CString::new(reference).map_err(|_| "Reference text contains NUL")?;
        self.generate(
            voice,
            &GenerationConfig {
                silence_scale: 0.2,
                speed: 1.0,
                num_steps: 10,
                reference_audio: pcm.1.as_ptr(),
                reference_audio_len,
                reference_sample_rate,
                reference_text: reference.as_ptr(),
                ..Default::default()
            },
            text,
            sink,
        )
    }

    fn open_tts(&self, config: &OfflineTtsConfig, paths: Vec<CString>) -> Result<Voice, String> {
        let create = symbol!(
            self,
            SherpaOnnxCreateOfflineTts,
            unsafe extern "C" fn(*const OfflineTtsConfig) -> *const Opaque
        );
        let destroy = symbol!(
            self,
            SherpaOnnxDestroyOfflineTts,
            unsafe extern "C" fn(*const Opaque)
        );
        // SAFETY: the configuration strings move into the handle and outlive the model.
        let tts = Owned::new(unsafe { create(config) }, destroy)?;
        Ok(Voice { tts, _paths: paths })
    }

    fn generate(
        &self,
        voice: &Voice,
        run: &GenerationConfig,
        text: &str,
        sink: Option<PcmSink<'_>>,
    ) -> Result<(u32, Vec<f32>), String> {
        type Callback = Option<unsafe extern "C" fn(*const f32, i32, f32, *mut c_void) -> i32>;
        let generate = symbol!(
            self,
            SherpaOnnxOfflineTtsGenerateWithConfig,
            unsafe extern "C" fn(
                *const Opaque,
                *const c_char,
                *const GenerationConfig,
                Callback,
                *mut c_void,
            ) -> *const GeneratedAudio
        );
        let free = symbol!(
            self,
            SherpaOnnxDestroyOfflineTtsGeneratedAudio,
            unsafe extern "C" fn(*const GeneratedAudio)
        );
        let text = CString::new(text).map_err(|_| "The text contains NUL")?;
        let mut state = sink.map(|sink| Sink {
            sink,
            stopped: false,
            sent: false,
        });
        let (callback, user): (Callback, *mut c_void) = match state.as_mut() {
            Some(state) => (Some(samples_ready), std::ptr::from_mut(state).cast()),
            None => (None, std::ptr::null_mut()),
        };
        // The callback is synchronous and does not keep its sample slice.
        unsafe {
            let ptr = generate(voice.tts.ptr, text.as_ptr(), run, callback, user);
            let owned = Owned::new(ptr, free);
            if state.as_ref().is_some_and(|s| s.stopped) {
                return Err("The speech consumer closed".into());
            }
            let audio = owned?;
            let data = &*audio.ptr;
            if data.samples.is_null() || data.n <= 0 || data.sample_rate <= 0 {
                return Err("Sherpa did not generate audio".into());
            }
            let samples = slice::from_raw_parts(data.samples, data.n as usize);
            if let Some(state) = state {
                if !state.sent && !(state.sink)(samples) {
                    return Err("The speech consumer closed".into());
                }
                Ok((data.sample_rate as u32, Vec::new()))
            } else {
                Ok((data.sample_rate as u32, samples.to_vec()))
            }
        }
    }
}

struct Sink<'a> {
    sink: &'a mut dyn FnMut(&[f32]) -> bool,
    stopped: bool,
    sent: bool,
}

unsafe extern "C" fn samples_ready(data: *const f32, count: i32, _: f32, user: *mut c_void) -> i32 {
    // Sherpa calls this with the live context and a slice valid until return.
    let state = unsafe { &mut *user.cast::<Sink<'_>>() };
    if state.stopped {
        return 0;
    }
    if data.is_null() || count <= 0 {
        return 1;
    }
    let samples = unsafe { slice::from_raw_parts(data, count as usize) };
    state.sent = true;
    state.stopped =
        !std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| (state.sink)(samples)))
            .unwrap_or(false);
    i32::from(!state.stopped)
}
