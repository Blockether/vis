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
        // Each pointer is valid until its matching Sherpa destroy call.
        unsafe { (self.destroy)(self.ptr) };
    }
}

macro_rules! symbol {
    ($self:expr, $name:ident, $ty:ty) => {{
        // The prototype comes from the same pinned header as the records.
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

impl Runtime {
    /// Run the pinned Parakeet TDT transducer and report consumed audio.
    pub fn transcribe(
        &self,
        dir: &Path,
        rate: u32,
        pcm: &[f32],
        mut progress: impl FnMut(u32),
    ) -> Result<Vec<Chunk>, String> {
        let sample_rate = i32::try_from(rate).map_err(|_| "Invalid PCM sample rate")?;
        let samples = pcm.len();
        let rate = duration(samples, sample_rate)?;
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
        // The configuration strings outlive the recognizer. Work never shares a handle.
        let recognizer = Owned::new(unsafe { create(&config) }, destroy)?;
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

    /// Generate Piper audio with the installed voice and eSpeak data.
    pub fn piper(
        &self,
        dir: &Path,
        model_file: &str,
        espeak: &Path,
        text: &str,
    ) -> Result<(u32, Vec<f32>), String> {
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
        self.generate(
            &config,
            &GenerationConfig {
                silence_scale: 0.2,
                speed: 1.0,
                ..Default::default()
            },
            Some(text),
            None,
        )
    }

    /// Generate Pocket audio from an installed reference recording and its text.
    pub fn pocket(
        &self,
        dir: &Path,
        pcm: (u32, &[f32]),
        reference: &str,
        text: &str,
    ) -> Result<(u32, Vec<f32>), String> {
        self.pocket_with(dir, pcm, reference, Some(text), None)
    }

    /// Deliver finite PCM chunks from the synchronous Sherpa callback.
    pub fn pocket_stream(
        &self,
        dir: &Path,
        pcm: (u32, &[f32]),
        reference: &str,
        text: &str,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let (rate, _) = self.pocket_with(dir, pcm, reference, Some(text), Some(sink))?;
        if rate != 24_000 {
            return Err("The Pocket voice must generate 24 kHz audio".into());
        }
        Ok(())
    }

    /// Open the pinned Pocket assets without producing audio.
    pub fn prepare_pocket(&self, dir: &Path) -> Result<(), String> {
        self.pocket_with(dir, (24_000, &[0.0]), "", None, None)
            .map(|_| ())
    }

    fn pocket_with(
        &self,
        dir: &Path,
        pcm: (u32, &[f32]),
        reference: &str,
        text: Option<&str>,
        sink: Option<PcmSink<'_>>,
    ) -> Result<(u32, Vec<f32>), String> {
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
        let reference_sample_rate =
            i32::try_from(pcm.0).map_err(|_| "Invalid reference sample rate")?;
        let reference_audio_len =
            i32::try_from(pcm.1.len()).map_err(|_| "The reference audio is too large")?;
        if reference_sample_rate <= 0 || reference_audio_len <= 0 {
            return Err("The reference audio is empty".into());
        }
        let reference = CString::new(reference).map_err(|_| "Reference text contains NUL")?;
        self.generate(
            &config,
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

    fn generate(
        &self,
        config: &OfflineTtsConfig,
        run: &GenerationConfig,
        text: Option<&str>,
        sink: Option<PcmSink<'_>>,
    ) -> Result<(u32, Vec<f32>), String> {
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
        let text = text
            .map(CString::new)
            .transpose()
            .map_err(|_| "The text contains NUL")?;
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
            let tts = Owned::new(create(config), destroy)?;
            let Some(text) = text else {
                return Ok((0, Vec::new()));
            };
            let ptr = generate(tts.ptr, text.as_ptr(), run, callback, user);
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
