//! File transcription shares model weights with live speech on the gateway.

use crate::{
    AsrResult, ConfidenceMethod, TranscriptMode, asr,
    assets::{self, Assets},
    lexicon::Lexicon,
    live::{Decoder, Previews},
    live_language::LanguageMemory,
    regions::Regions,
    resident::{ModelIdle, expired},
    vad,
};
use std::{
    path::Path,
    sync::{Arc, Mutex},
    time::Instant,
};
use vis_gateway_core::ports::{SpeechLanguage, SpeechSession};

#[derive(Debug)]
struct VadWeights {
    model: vis_inference_c::Vad,
    used: Mutex<Instant>,
}

/// Pin the shared weights for a batch detection or a live detector's lifetime.
#[derive(Debug)]
struct VadUse(Arc<VadWeights>);

impl Drop for VadUse {
    fn drop(&mut self) {
        if let Ok(mut used) = self.0.used.lock() {
            *used = Instant::now();
        }
    }
}

/// Speech probability detector for a live audio stream.
#[derive(Debug)]
pub struct SpeechDetector {
    stream: vad::SpeechDetector,
    _weights: VadUse,
}

impl SpeechDetector {
    pub fn push(&mut self, pcm: &[i16]) -> Result<Vec<f32>, String> {
        self.stream.push(pcm)
    }

    pub fn reset(&mut self) {
        self.stream.reset();
    }
}

/// Installation state without loading either model.
#[derive(Debug)]
pub struct TranscriptionStatus {
    pub asr: bool,
    pub vad: bool,
}

/// How a recording becomes text.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Writing<'a> {
    pub(crate) mode: TranscriptMode,
    pub(crate) lexicon: &'a Lexicon,
    /// The text prefers software words over others that sound the same.
    pub(crate) software: bool,
}

impl<'a> Writing<'a> {
    /// What people say to Vis.
    pub(crate) fn to_vis(lexicon: &'a Lexicon) -> Self {
        Self {
            mode: TranscriptMode::Clean,
            lexicon,
            software: true,
        }
    }
}

/// Reuse one recognizer and speech detector across recordings.
pub struct Transcriber {
    pub(crate) assets: Arc<Assets>,
    pub(crate) state: Mutex<Decoder>,
    pub(crate) previews: Mutex<Previews>,
    pub(crate) languages: LanguageMemory,
    pub(crate) confidence_method: ConfidenceMethod,
    /// FireRedVAD weights, shared by the detectors of recordings and live sessions.
    vad: Mutex<Option<Arc<VadWeights>>>,
}

impl std::fmt::Debug for Transcriber {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Transcriber").finish_non_exhaustive()
    }
}

impl Transcriber {
    pub(crate) fn new(assets: Arc<Assets>) -> Self {
        Self {
            assets,
            state: Mutex::default(),
            previews: Mutex::default(),
            languages: LanguageMemory::default(),
            confidence_method: ConfidenceMethod::default(),
            vad: Mutex::default(),
        }
    }

    pub fn status(models_dir: &Path) -> TranscriptionStatus {
        let store = Assets::at(models_dir.to_owned());
        TranscriptionStatus {
            asr: store.installed(store.entry(asr::ASSET)),
            vad: store.installed(store.entry(vad::ASSET)),
        }
    }

    /// Report the model, phase and percentage for each installation.
    pub fn install(
        models_dir: &Path,
        mut report: impl FnMut(&str, &str, u64),
    ) -> Result<(), String> {
        let store = Assets::at(models_dir.to_owned());
        for asset in store.required(asr::ENGINE)? {
            let model = match asset.id.as_str() {
                asr::ASSET => "asr",
                vad::ASSET => "vad",
                _ => return Err("Unknown transcription model".into()),
            };
            let dir = store.dir(asset);
            let mut last = 0;
            report(model, "checking", 0);
            assets::install(asset, &dir, |phase, percent| {
                if percent > last {
                    last = percent;
                    report(model, phase, percent);
                }
            })
            .map_err(|err| err.to_string())?;
            report(model, "complete", 100);
        }
        Ok(())
    }

    /// Load both models from an explicit directory without opening a Vis profile.
    pub fn open(models_dir: &Path) -> Result<Self, String> {
        let transcriber = Self::new(Arc::new(Assets::at(models_dir.to_owned())));
        transcriber.vad_model()?;
        transcriber.prepare()?;
        Ok(transcriber)
    }

    /// Select how this transcriber scores words across all recordings and retries.
    #[must_use]
    pub fn with_confidence_method(mut self, method: ConfidenceMethod) -> Self {
        self.confidence_method = method;
        self
    }

    /// Decode mono 16 kHz samples. Pass None for automatic language detection.
    pub fn transcribe(
        &self,
        pcm: &[f32],
        language: Option<&str>,
        mode: TranscriptMode,
        progress: impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        self.transcribe_recording(asr::Recording::pcm(pcm), language, mode, progress)
    }

    /// Read only the WAV ranges needed for detection, decoding and boundary repair.
    pub fn transcribe_wav(
        &self,
        wav: vis_inference_c::Wav,
        language: Option<&str>,
        mode: TranscriptMode,
        progress: impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        self.transcribe_recording(asr::Recording::wav(wav), language, mode, progress)
    }

    /// Transcribe a WAV or PCM recording with optional cancellation between reads.
    pub fn transcribe_recording(
        &self,
        recording: asr::Recording<'_>,
        language: Option<&str>,
        mode: TranscriptMode,
        mut progress: impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        self.transcribe_with(
            recording,
            false,
            Writing {
                mode,
                lexicon: &Lexicon::default(),
                software: false,
            },
            language.map(asr::Language::Selected),
            &mut progress,
        )
    }

    pub(crate) fn transcribe_with(
        &self,
        mut pcm: asr::Recording<'_>,
        preserve_audio: bool,
        writing: Writing<'_>,
        language: Option<asr::Language<'_>>,
        progress: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let detector = self.vad_model()?;
        let mut detected = 0;
        let regions = Regions::scan(&detector.0.model, &mut pcm, |percent| {
            if percent > detected {
                detected = percent;
                progress(percent);
            }
        })?;
        let windows = regions.windows(pcm.len(), preserve_audio);
        let mut row = self.batch(
            pcm,
            &windows,
            asr::Final {
                mode: writing.mode,
                confidence_method: self.confidence_method,
                lexicon: writing.lexicon,
                software: writing.software,
                speech: &|part| Regions::detect(&detector.0.model, part).unwrap_or_default(),
            },
            language,
            &mut |percent| progress(detected + (100 - detected) * percent / 100),
        )?;
        row.speech_spans_ms = Some(regions.intervals());
        Ok(row)
    }

    /// The final reading of one utterance, in dictation and in a voice session. `live` is the text that the speaker saw.
    /// A client that names a `language` gets a plain reading in it, and in the detected one if the recognizer does
    /// not know it.
    /// `lead` is the audio just before `pcm` in the same recording. It gives context, and its words are left out.
    pub(crate) fn finish(
        &self,
        audio: (&[f32], &[f32]),
        live: Option<&str>,
        session: &SpeechSession,
        language: &SpeechLanguage,
        writing: Writing<'_>,
    ) -> Result<AsrResult, String> {
        let reading = self.read_final(audio, live, session, language, writing)?;
        if *language == SpeechLanguage::Learned {
            self.languages.learn(session, &reading);
        }
        Ok(reading)
    }

    /// `finish` without learning from it.
    pub(crate) fn read_final(
        &self,
        (lead, pcm): (&[f32], &[f32]),
        live: Option<&str>,
        session: &SpeechSession,
        language: &SpeechLanguage,
        writing: Writing<'_>,
    ) -> Result<AsrResult, String> {
        let read = |pcm: &[f32], language: Option<asr::Language<'_>>| {
            self.transcribe_with(
                asr::Recording::pcm(pcm),
                true,
                writing,
                language,
                &mut |_| {},
            )
        };
        if *language != SpeechLanguage::Learned {
            return read(pcm, language.code().map(asr::Language::Selected));
        }
        let expected = self.languages.expected(session);
        let expected = expected.as_ref().map(asr::Language::Expected);
        if let Some(live) = live
            && asr::has_room_for_lead(lead, pcm)
        {
            let reading = asr::without_lead(read(&[lead, pcm].concat(), expected)?, lead, pcm);
            if asr::covers(&reading.text, live) && !asr::loses_edge(live, &reading, writing.lexicon)
            {
                return Ok(reading);
            }
        }
        let mut reading = read(pcm, expected)?;
        if let Some(live) = live
            && let Some(recovered) =
                asr::recover_short_final(live, &reading.text, pcm, |pcm| read(pcm, expected).ok())
        {
            reading = AsrResult {
                speech_spans_ms: reading.speech_spans_ms,
                ..recovered
            };
        }
        // No reading may take back words that the speaker saw.
        Ok(match live {
            Some(live) => asr::keep_seen(live, reading, writing.lexicon),
            None => reading,
        })
    }

    pub(crate) fn sweep(&self, now: Instant, idle: &ModelIdle, pressure: bool) {
        self.sweep_decoder(now, idle.for_model(asr::ASSET), pressure);
        if let Ok(mut slot) = self.vad.try_lock()
            && slot.as_ref().is_some_and(|weights| {
                Arc::strong_count(weights) == 1
                    && weights
                        .used
                        .lock()
                        .is_ok_and(|used| expired(now, *used, idle.for_model(vad::ASSET), pressure))
            })
        {
            *slot = None;
        }
    }

    /// Loads the detector weights on the first call.
    pub(crate) fn speech_detector(&self) -> Result<SpeechDetector, String> {
        let weights = self.vad_model()?;
        Ok(SpeechDetector {
            stream: vad::SpeechDetector::new(&weights.0.model)?,
            _weights: weights,
        })
    }

    /// Speech probabilities of audio at the rate of the models.
    pub(crate) fn vad_stream(&self) -> Result<vis_inference_c::VadStream, String> {
        let weights = self.vad_model()?;
        weights.0.model.stream().map_err(|err| err.to_string())
    }

    fn vad_model(&self) -> Result<VadUse, String> {
        let mut slot = self.vad.lock().map_err(|_| "The speech detector failed")?;
        if let Some(weights) = slot.as_ref() {
            return Ok(VadUse(Arc::clone(weights)));
        }
        let asset = self.assets.entry(vad::ASSET);
        if !self.assets.installed(asset) {
            return Err("The FireRedVAD speech detector is not installed".into());
        }
        let weights = Arc::new(VadWeights {
            model: vad::open(&self.assets.dir(asset))?,
            used: Mutex::new(Instant::now()),
        });
        *slot = Some(Arc::clone(&weights));
        Ok(VadUse(weights))
    }
}
