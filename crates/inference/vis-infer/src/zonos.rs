//! ZONOS3-Mini voice engine (C++ on ggml, `zonos/`): speech in 43 languages in the voice of a speaker embedding.

use std::ffi::{CString, c_char, c_int};
use std::fmt;
use std::path::Path;
use std::ptr::{self, NonNull};
use std::sync::{Mutex, PoisonError};

use crate::Error;

#[repr(C)]
struct RawZonos {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn vz_load(
        backbone: *const c_char,
        codec: *const c_char,
        speaker: *const c_char,
    ) -> *mut RawZonos;
    fn vz_free(e: *mut RawZonos);
    fn vz_rate(e: *const RawZonos) -> c_int;
    fn vz_speaker_dim(e: *const RawZonos) -> c_int;
    fn vz_embed(e: *mut RawZonos, pcm: *const f32, n: usize, out: *mut f32, cap: usize) -> c_int;
    fn vz_speak(
        e: *mut RawZonos,
        text: *const c_char,
        embedding: *const f32,
        dim: usize,
        seed: u32,
        out: *mut *mut f32,
        n: *mut usize,
    ) -> c_int;
    fn vz_free_pcm(pcm: *mut f32);
}

/// File names of the three GGUF parts inside a ZONOS3 model directory.
pub const ZONOS_FILES: [&str; 3] = ["backbone-ptq.gguf", "zac-keep2.gguf", "spk-encoder.gguf"];

struct Engine(NonNull<RawZonos>);

// SAFETY: the engine is only used behind the Mutex in `Zonos`, one call at a time.
unsafe impl Send for Engine {}

impl Drop for Engine {
    fn drop(&mut self) {
        // SAFETY: the pointer came from vz_load and is freed once.
        unsafe { vz_free(self.0.as_ptr()) }
    }
}

/// One loaded ZONOS3-Mini engine. Calls run one at a time.
pub struct Zonos {
    engine: Mutex<Engine>,
    rate: u32,
    dim: usize,
}

fn path_arg(dir: &Path, name: &str) -> Result<CString, Error> {
    let path = dir.join(name);
    CString::new(path.as_os_str().to_string_lossy().as_bytes())
        .map_err(|_| Error::Load(path.display().to_string()))
}

impl Zonos {
    /// Loads the backbone, codec and speaker encoder from `dir` (see [`ZONOS_FILES`]).
    pub fn open(dir: &Path) -> Result<Self, Error> {
        let [backbone, codec, speaker] = ZONOS_FILES;
        let (backbone, codec, speaker) = (
            path_arg(dir, backbone)?,
            path_arg(dir, codec)?,
            path_arg(dir, speaker)?,
        );
        // SAFETY: the three paths are valid NUL-terminated strings.
        let raw = unsafe { vz_load(backbone.as_ptr(), codec.as_ptr(), speaker.as_ptr()) };
        let raw = NonNull::new(raw).ok_or_else(|| Error::Load(dir.display().to_string()))?;
        let engine = Engine(raw);
        // SAFETY: the engine is loaded.
        let rate = unsafe { vz_rate(engine.0.as_ptr()) };
        // SAFETY: the engine is loaded.
        let dim = unsafe { vz_speaker_dim(engine.0.as_ptr()) };
        Ok(Self {
            rate: u32::try_from(rate).map_err(|_| Error::Load(dir.display().to_string()))?,
            dim: usize::try_from(dim).map_err(|_| Error::Load(dir.display().to_string()))?,
            engine: Mutex::new(engine),
        })
    }

    /// Output and embedding input sample rate (44.1 kHz).
    #[must_use]
    pub const fn rate(&self) -> u32 {
        self.rate
    }

    /// Size of a speaker embedding.
    #[must_use]
    pub const fn speaker_dim(&self) -> usize {
        self.dim
    }

    /// Speaker embedding of mono audio at [`Zonos::rate`]. Compute it once per voice.
    pub fn embed(&self, pcm: &[f32]) -> Result<Vec<f32>, Error> {
        if pcm.is_empty() || pcm.iter().any(|s| !s.is_finite()) {
            return Err(Error::Audio("reference audio is empty or not finite"));
        }
        let mut out = vec![0.0_f32; self.dim];
        let engine = self.engine.lock().unwrap_or_else(PoisonError::into_inner);
        // SAFETY: pcm and out are valid for their lengths; the lock gives one caller at a time.
        let got = unsafe {
            vz_embed(
                engine.0.as_ptr(),
                pcm.as_ptr(),
                pcm.len(),
                out.as_mut_ptr(),
                out.len(),
            )
        };
        if usize::try_from(got).ok() != Some(self.dim) {
            return Err(Error::Decode);
        }
        Ok(out)
    }

    /// Speaks `text` (language read from the text) in the voice of `embedding`. Mono audio at [`Zonos::rate`].
    pub fn speak(&self, text: &str, embedding: &[f32], seed: u32) -> Result<Vec<f32>, Error> {
        if embedding.len() != self.dim {
            return Err(Error::Audio("speaker embedding has the wrong size"));
        }
        let text = CString::new(text).map_err(|_| Error::Decode)?;
        let mut out: *mut f32 = ptr::null_mut();
        let mut n = 0_usize;
        let engine = self.engine.lock().unwrap_or_else(PoisonError::into_inner);
        // SAFETY: valid text and embedding; out and n are written by the engine.
        let status = unsafe {
            vz_speak(
                engine.0.as_ptr(),
                text.as_ptr(),
                embedding.as_ptr(),
                embedding.len(),
                seed,
                &raw mut out,
                &raw mut n,
            )
        };
        drop(engine);
        let Some(pcm) = NonNull::new(out) else {
            return Err(Error::Decode);
        };
        // SAFETY: on success the engine wrote n samples at out.
        let samples =
            (status == 0).then(|| unsafe { std::slice::from_raw_parts(pcm.as_ptr(), n) }.to_vec());
        // SAFETY: out was allocated by vz_speak and is freed once.
        unsafe { vz_free_pcm(pcm.as_ptr()) };
        samples.ok_or(Error::Decode)
    }
}

impl fmt::Debug for Zonos {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Zonos")
            .field("rate", &self.rate)
            .field("dim", &self.dim)
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Needs `VIS_INFER_ZONOS_DIR` with the three GGUF files.
    #[test]
    fn speaks_in_a_voice_from_its_embedding() {
        let Ok(dir) = std::env::var("VIS_INFER_ZONOS_DIR") else {
            return;
        };
        let zonos = Zonos::open(Path::new(&dir)).unwrap();
        assert_eq!(zonos.rate(), 44_100);
        let tone: Vec<f32> = (0..44_100 * 3)
            .map(|i| {
                (f32::from(u16::try_from(i % 400).unwrap()) / 400.0 * std::f32::consts::TAU).sin()
                    * 0.3
            })
            .collect();
        let voice = zonos.embed(&tone).unwrap();
        assert_eq!(voice.len(), zonos.speaker_dim());
        let pcm = zonos
            .speak("Dzień dobry, to jest test.", &voice, 1)
            .unwrap();
        assert!(pcm.len() > 44_100 / 2, "{} samples", pcm.len());
        assert!(zonos.speak("x", &voice[1..], 1).is_err());
    }
}
