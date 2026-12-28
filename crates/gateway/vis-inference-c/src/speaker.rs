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

#[repr(C)]
struct RawAudio {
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
    fn tstt_voice_audio_new(speed: f64, silence: c_int) -> *mut RawAudio;
    fn tstt_voice_audio_feed(
        audio: *mut RawAudio,
        pcm: *const f32,
        n: c_int,
        last: c_int,
        ready: *mut *const f32,
    ) -> c_int;
    fn tstt_voice_audio_ended(audio: *const RawAudio) -> c_int;
    fn tstt_voice_audio_free(audio: *mut RawAudio);
}

/// Makes the raw audio of one sentence ready to play: no silence at the edges, no long pause, a higher tempo with
/// the same pitch. The size of the pieces does not change the result.
struct Polish(NonNull<RawAudio>);

impl Polish {
    fn new(speed: f64, silence: Option<usize>) -> Result<Self, Error> {
        let silence =
            c_int::try_from(silence.unwrap_or_default()).map_err(|_| Error::Option("silence"))?;
        // SAFETY: the call takes plain numbers.
        NonNull::new(unsafe { tstt_voice_audio_new(speed, silence) })
            .map(Self)
            .ok_or(Error::Option("speed"))
    }

    /// The audio that is ready after `pcm`. `last` ends the sentence.
    fn feed(&mut self, pcm: &[f32], last: bool) -> Result<&[f32], Error> {
        let n = c_int::try_from(pcm.len()).map_err(|_| Error::Option("length"))?;
        let mut ready = std::ptr::null();
        // SAFETY: `pcm` holds `n` values.
        let len = unsafe {
            tstt_voice_audio_feed(
                self.0.as_ptr(),
                pcm.as_ptr(),
                n,
                last.into(),
                &raw mut ready,
            )
        };
        match usize::try_from(len).map_err(|_| Error::Decode)? {
            0 => Ok(&[]),
            // SAFETY: the engine keeps `len` values there until the next call, which needs `&mut self`.
            len => Ok(unsafe { std::slice::from_raw_parts(ready, len) }),
        }
    }

    fn ended(&self) -> bool {
        // SAFETY: the pointer is alive.
        unsafe { tstt_voice_audio_ended(self.0.as_ptr()) != 0 }
    }
}

impl Drop for Polish {
    fn drop(&mut self) {
        // SAFETY: the pointer came from tstt_voice_audio_new.
        unsafe { tstt_voice_audio_free(self.0.as_ptr()) };
    }
}

/// One text to say.
#[derive(Clone, Copy, Debug)]
pub struct Line<'a> {
    pub tokens: &'a [u32],
    pub latents: &'a [f32],
    pub seed: u64,
    pub max_steps: usize,
    /// 1.0 is the tempo of the model.
    pub speed: f64,
    /// This many samples of silence after a sound end the line.
    pub silence: Option<usize>,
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

    /// Speak a line that is ready to play. `sink` gets the audio in pieces and returns false to stop.
    pub fn say_line(
        &mut self,
        line: &Line<'_>,
        mut sink: impl FnMut(&[f32]) -> bool,
    ) -> Result<(), Error> {
        let mut polish = Polish::new(line.speed, line.silence)?;
        let mut result = Ok(());
        let mut wanted = true;
        self.say(
            line.tokens,
            line.latents,
            line.seed,
            line.max_steps,
            |pcm| {
                match polish.feed(pcm, false) {
                    Ok(ready) => wanted = ready.is_empty() || sink(ready),
                    Err(error) => result = Err(error),
                }
                wanted && result.is_ok() && !polish.ended()
            },
        )?;
        result?;
        if wanted {
            let rest = polish.feed(&[], true)?;
            if !rest.is_empty() {
                sink(rest);
            }
        }
        Ok(())
    }
}

impl Drop for Speaker {
    fn drop(&mut self) {
        // SAFETY: the pointer came from tstt_voice_new and nothing uses it after this.
        unsafe { tstt_voice_free(self.raw.as_ptr()) };
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tone(hz: f32, len: usize) -> Vec<f32> {
        (0..len)
            .map(|at| 0.5 * (at as f32 * hz * std::f32::consts::TAU / 24_000.0).sin())
            .collect()
    }

    fn polish(pcm: &[f32], piece: usize, speed: f64, silence: Option<usize>) -> Vec<f32> {
        let mut polish = Polish::new(speed, silence).unwrap();
        let mut out = Vec::new();
        for part in pcm.chunks(piece) {
            out.extend_from_slice(polish.feed(part, false).unwrap());
        }
        out.extend_from_slice(polish.feed(&[], true).unwrap());
        out
    }

    fn crossings(pcm: &[f32]) -> f64 {
        let up = pcm.windows(2).filter(|p| p[0] < 0.0 && p[1] >= 0.0).count();
        up as f64 / pcm.len() as f64
    }

    #[test]
    fn speech_gets_shorter_and_keeps_its_pitch() {
        for hz in [110.0, 220.0, 317.0] {
            let pcm = tone(hz, 48_000);
            let fast = polish(&pcm, 1920, 1.1, None);
            let ratio = pcm.len() as f64 / fast.len() as f64;
            assert!((1.07..1.13).contains(&ratio), "{hz} Hz: {ratio}");
            let pitch = crossings(&fast) / crossings(&pcm);
            assert!((0.98..1.02).contains(&pitch), "{hz} Hz: {pitch}");
            let jump = |pcm: &[f32]| {
                pcm.windows(2)
                    .map(|p| (p[1] - p[0]).abs())
                    .fold(0.0, f32::max)
            };
            assert!(jump(&fast) < jump(&pcm) * 1.5, "a click at {hz} Hz");
        }
    }

    #[test]
    fn silence_goes_from_the_edges_and_from_long_pauses() {
        let mut pcm = vec![0.0; 24_000];
        pcm.extend(tone(200.0, 24_000));
        pcm.extend(vec![0.0; 48_000]);
        pcm.extend(tone(300.0, 24_000));
        pcm.extend(vec![0.0; 24_000]);
        let out = polish(&pcm, 1920, 1.0, None);
        let wanted = 720 + 24_000 + 9_600 + 24_000 + 1_200;
        assert!(out.len().abs_diff(wanted) <= 480, "{}", out.len());
        let ended = polish(&pcm, 1920, 1.0, Some(9_600));
        assert!(
            ended.len().abs_diff(720 + 24_000 + 1_200) <= 480,
            "{}",
            ended.len()
        );
    }

    #[test]
    fn the_size_of_the_pieces_changes_nothing() {
        for len in [0, 100, 240, 2_000, 3_599, 3_600, 5_111, 30_000] {
            let pcm = tone(170.0, len);
            let whole = polish(&pcm, len.max(1), 1.1, None);
            assert!(whole.len() <= len);
            for piece in [97, 240, 1_920, 7_680] {
                assert!(polish(&pcm, piece, 1.1, None) == whole, "{len} in {piece}");
            }
        }
    }
}
