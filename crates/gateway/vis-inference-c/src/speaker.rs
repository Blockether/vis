//! Text to speech with a `.tstt` file of Pokka.

use crate::{Error, Model, RawModel};
use std::{ffi::c_int, fmt, ptr::NonNull};

/// Sample rate of the speech.
pub const SPEECH_RATE: u32 = 24_000;
/// Values in one frame of a voice.
pub const VOICE_WIDTH: usize = 32;
/// `TSTT_VOICE_PCM` of the engine.
const PIECE: usize = 58 * 240;

#[repr(C)]
struct RawVoice {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn tstt_voice_new(model: *const RawModel, threads: c_int) -> *mut RawVoice;
    fn tstt_voice_begin(
        voice: *mut RawVoice,
        tokens: *const u32,
        n_tokens: c_int,
        latents: *const f32,
        frames: c_int,
        seed: u64,
        max_steps: c_int,
    ) -> c_int;
    fn tstt_voice_next(voice: *mut RawVoice, pcm: *mut f32) -> c_int;
    fn tstt_voice_free(voice: *mut RawVoice);
}

/// Says one text at a time. It keeps its buffers and threads for the next text.
pub struct Speaker {
    raw: NonNull<RawVoice>,
    pcm: Vec<f32>,
    /// The engine reads the weights of the model until the voice is gone.
    _model: Model,
}

// SAFETY: the engine state has no tie to the thread that made it, and `&mut self` keeps calls apart.
unsafe impl Send for Speaker {}

impl fmt::Debug for Speaker {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Speaker")
    }
}

impl Speaker {
    /// Fails for a model that does not speak.
    pub fn new(model: &Model, threads: usize) -> Result<Self, Error> {
        let threads = c_int::try_from(threads).map_err(|_| Error::Option("threads"))?;
        // SAFETY: the model is alive, and the voice keeps a clone of it.
        let raw = NonNull::new(unsafe { tstt_voice_new(model.0.raw.as_ptr(), threads) })
            .ok_or(Error::Option("model"))?;
        Ok(Self {
            raw,
            pcm: vec![0.0; PIECE],
            _model: model.clone(),
        })
    }

    /// Speak `tokens` with the voice `latents`. `sink` gets the audio in pieces and returns false to stop.
    pub fn say(
        &mut self,
        tokens: &[u32],
        latents: &[f32],
        seed: u64,
        max_steps: usize,
        mut sink: impl FnMut(&[f32]) -> bool,
    ) -> Result<(), Error> {
        if !latents.len().is_multiple_of(VOICE_WIDTH) {
            return Err(Error::Option("voice"));
        }
        let count = |n: usize| c_int::try_from(n).map_err(|_| Error::Option("length"));
        // SAFETY: both slices hold as many values as the call says.
        let begun = unsafe {
            tstt_voice_begin(
                self.raw.as_ptr(),
                tokens.as_ptr(),
                count(tokens.len())?,
                latents.as_ptr(),
                count(latents.len() / VOICE_WIDTH)?,
                seed,
                count(max_steps)?,
            )
        };
        if begun != 0 {
            return Err(Error::Decode);
        }
        loop {
            // SAFETY: the buffer holds the largest piece that the engine writes.
            let n = unsafe { tstt_voice_next(self.raw.as_ptr(), self.pcm.as_mut_ptr()) };
            let n = usize::try_from(n).map_err(|_| Error::Decode)?;
            let piece = self.pcm.get(..n).ok_or(Error::Decode)?;
            if piece.is_empty() || !sink(piece) {
                return Ok(());
            }
        }
    }
}

impl Drop for Speaker {
    fn drop(&mut self) {
        // SAFETY: the pointer came from tstt_voice_new and nothing uses it after this.
        unsafe { tstt_voice_free(self.raw.as_ptr()) };
    }
}
