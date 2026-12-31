//! Dictation in one process: the audio of a microphone goes in, live text comes out. The speech detector finds the
//! phrases. Each phrase shows live text, and a full reading replaces it when the phrase ends.

use std::{sync::Arc, time::Duration};

use vis_contract::transcription::{Event, Language};
use vis_gateway_core::ports::{SpeechLanguage, SpeechSession};
use vis_inference_c::{VAD_HOP, VadStream};

use crate::{
    Transcriber, TranscriptMode,
    asr::{RATE, SECOND, seconds},
    lexicon::Lexicon,
    live_language,
    live_text::LiveText,
    transcriber::Writing,
    transcription::Transcript,
};

/// Detector values in one second.
const HOPS: usize = SECOND / VAD_HOP;
/// Audio between two looks at the detector.
const STEP: usize = SECOND / 20;
/// Smoothed probability that counts as speech, and the values that it averages: the FireRedVAD defaults.
const SPEECH: f32 = 0.5;
const SMOOTH: usize = 5;
/// Speech must last this long to start a phrase. A click is shorter.
const LEAST_SPEECH: usize = HOPS * 12 / 100;
/// Audio kept from before the speech. The first sound can be soft.
const PREROLL: usize = SECOND / 2;
/// The end of the phrase before, as context for the next one.
const LEAD: usize = 2 * SECOND;
/// A short pause ends a phrase that is long enough to read well.
const PAUSE: usize = HOPS * 3 / 10;
const PHRASE: usize = 6 * SECOND;
/// A long pause ends each phrase.
const LONG_PAUSE: usize = HOPS * 3 / 2;
/// The recognizer reads this much at once.
const LONGEST: usize = 20 * SECOND;
/// The live reader gets a peak of at least this. Noise below the faintest voice stays faint.
const LOUD: f32 = 0.1;
const FAINTEST: f32 = 0.01;

/// Speech and silence from the values of the detector.
#[derive(Default)]
struct Ear {
    recent: std::collections::VecDeque<f32>,
    /// Values with speech since the last phrase, without a break.
    voiced: usize,
    /// Values without speech since the last one with speech.
    quiet: usize,
}

impl Ear {
    fn hear(&mut self, probabilities: &[f32]) {
        for &probability in probabilities {
            if self.recent.len() == SMOOTH {
                self.recent.pop_front();
            }
            self.recent.push_back(probability);
            if self.recent.iter().sum::<f32>() >= SPEECH * SMOOTH as f32 {
                self.voiced = self.voiced.saturating_add(1);
                self.quiet = 0;
            } else {
                self.quiet = self.quiet.saturating_add(1);
                self.voiced = 0;
            }
        }
    }
}

/// One dictation. Give it all audio of the microphone, silence too.
pub struct Dictation {
    asr: Arc<Transcriber>,
    language: SpeechLanguage,
    mode: TranscriptMode,
    /// Values without speech that end the dictation.
    patience: Option<usize>,
    detector: VadStream,
    ear: Ear,
    /// The open phrase, or the audio before the next one.
    pcm: Vec<f32>,
    /// The samples before `pcm`.
    start: usize,
    lead: Vec<f32>,
    /// The live text of the open phrase, and the samples of `pcm` that it has.
    live: Option<LiveText>,
    fed: usize,
    preview: String,
    /// The language of the phrase before. The live text of a new phrase has too little audio to detect it.
    spoken: Option<Language>,
    text: String,
    transcript: Transcript,
    ended: bool,
}

impl std::fmt::Debug for Dictation {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Dictation").finish_non_exhaustive()
    }
}

impl Dictation {
    /// `None` as `language` detects it. After `silence` the dictation ends itself, but not before the first words.
    pub fn open(
        asr: Arc<Transcriber>,
        language: Option<&str>,
        mode: TranscriptMode,
        silence: Option<Duration>,
    ) -> Result<Self, String> {
        Ok(Self {
            detector: asr.vad_stream()?,
            asr,
            language: language.map_or(SpeechLanguage::Learned, |code| {
                SpeechLanguage::Named(code.into())
            }),
            mode,
            patience: silence
                .map(|time| usize::try_from(time.as_millis()).unwrap_or(usize::MAX) / 10),
            ear: Ear::default(),
            pcm: Vec::new(),
            start: 0,
            lead: Vec::new(),
            live: None,
            fed: 0,
            preview: String::new(),
            spoken: None,
            text: String::new(),
            transcript: Transcript::default(),
            ended: false,
        })
    }

    /// Feeds mono 16 kHz samples. Audio that waited can come in one call: that is faster than many calls.
    pub fn push(&mut self, samples: &[f32]) -> Result<Event, String> {
        for step in samples.chunks(STEP) {
            if self.ended {
                break;
            }
            self.pcm.extend_from_slice(step);
            let heard = self.detector.feed(step).map_err(|err| err.to_string())?;
            self.ear.hear(&heard);
            if self.live.is_none() {
                self.wait()?;
            } else if let Some(end) = self.cut() {
                self.read(end)?;
            }
            self.ended = !self.text.is_empty()
                && self.live.is_none()
                && self.patience.is_some_and(|most| self.ear.quiet >= most);
        }
        self.show()?;
        Ok(Event::Dictation {
            text: self.text.clone(),
            preview: self.preview.clone(),
            speaking: !self.ended && self.live.is_some() && self.ear.quiet == 0,
            ended: self.ended,
        })
    }

    /// Reads the open phrase and returns all text with its times.
    pub fn finish(mut self) -> Result<Event, String> {
        if self.live.is_some() || (self.ear.voiced > 0 && !self.ended) {
            self.read(self.pcm.len())?;
        }
        Ok(self.transcript.into_event(Some(self.text)))
    }

    /// Opens a phrase when speech lasts, or forgets old silence.
    fn wait(&mut self) -> Result<(), String> {
        if self.ear.voiced >= LEAST_SPEECH {
            let language = self.language.code().or(self.spoken.map(Language::wire));
            self.live = Some(self.asr.live_text(language)?);
        } else {
            let voiced = self.ear.voiced.saturating_mul(VAD_HOP);
            let old = self
                .pcm
                .len()
                .saturating_sub(PREROLL.saturating_add(voiced));
            self.pcm.drain(..old);
            self.start = self.start.saturating_add(old);
        }
        Ok(())
    }

    /// The samples of the open phrase, when it ends here.
    fn cut(&self) -> Option<usize> {
        let long = self
            .patience
            .map_or(LONG_PAUSE, |most| most.min(LONG_PAUSE));
        let len = self.pcm.len();
        if self.ear.quiet >= long || (self.ear.quiet >= PAUSE && len >= PHRASE) {
            // Half of the pause stays before the next phrase.
            let after = self.ear.quiet.min(PAUSE) / 2;
            return Some(len.saturating_sub(after.saturating_mul(VAD_HOP)));
        }
        (len >= LONGEST).then(|| quietest(&self.pcm))
    }

    /// Gives the live text the audio that it does not have yet.
    fn show(&mut self) -> Result<(), String> {
        if let Some(live) = &mut self.live {
            let fresh = self.pcm.get(self.fed..).unwrap_or_default();
            // The live reader can miss a whole phrase of a quiet voice.
            let peak = self.pcm.iter().fold(FAINTEST, |peak, v| peak.max(v.abs()));
            let gain = (LOUD / peak).max(1.0);
            let fresh: Vec<f32> = fresh.iter().map(|v| v * gain).collect();
            let text = live.feed(&fresh).map_err(|err| err.to_string())?;
            text.clone_into(&mut self.preview);
            self.fed = self.pcm.len();
        }
        Ok(())
    }

    /// Ends the phrase after `end` samples. The rest of the audio starts the next one.
    fn read(&mut self, end: usize) -> Result<(), String> {
        self.show()?;
        let rest = self.pcm.split_off(end.min(self.pcm.len()));
        let pcm = std::mem::replace(&mut self.pcm, rest);
        let live = std::mem::take(&mut self.preview);
        self.live = None;
        self.fed = 0;
        let session = SpeechSession {
            id: String::new(),
            title: None,
        };
        let mut reading = self.asr.read_final(
            (&self.lead, &pcm),
            Some(&live)
                .filter(|live| !live.is_empty())
                .map(String::as_str),
            &session,
            &self.language,
            Writing {
                mode: self.mode,
                lexicon: &Lexicon::default(),
                software: false,
            },
        )?;
        if !reading.text.is_empty() {
            if !self.text.is_empty() {
                self.text.push(' ');
            }
            self.text.push_str(&reading.text);
            self.spoken = live_language::confident(&reading.text)
                .and_then(|code| Language::from_wire(&code))
                .or(self.spoken);
        }
        let start = seconds(self.start, RATE);
        for word in &mut reading.words {
            word.start_seconds += start;
            word.end_seconds += start;
        }
        self.transcript.append(0, reading);
        self.start = self.start.saturating_add(pcm.len());
        self.lead = pcm
            .get(pcm.len().saturating_sub(LEAD)..)
            .unwrap_or_default()
            .to_vec();
        Ok(())
    }
}

/// The middle of the quietest 300 ms in the last 40 % of `pcm`. Someone who never pauses is cut there.
fn quietest(pcm: &[f32]) -> usize {
    const FRAME: usize = SECOND / 50;
    const FRAMES: usize = 15;
    let energy: Vec<f32> = pcm
        .as_chunks::<FRAME>()
        .0
        .iter()
        .map(|frame| frame.iter().map(|v| v * v).sum())
        .collect();
    let late = energy.len().saturating_mul(6) / 10;
    energy
        .windows(FRAMES)
        .map(|part| part.iter().sum::<f32>())
        .enumerate()
        .skip(late)
        .min_by(|(_, a), (_, b)| a.total_cmp(b))
        .map_or(pcm.len(), |(frame, _)| {
            frame.saturating_add(FRAMES / 2).saturating_mul(FRAME)
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_click_is_not_speech_and_a_pause_is_counted() {
        let mut ear = Ear::default();
        ear.hear(&[1.0; 6]);
        assert!(ear.voiced < LEAST_SPEECH);
        ear.hear(&[0.0; SMOOTH]);
        assert_eq!(ear.voiced, 0);
        ear.hear(&[1.0; 30]);
        assert!(ear.voiced >= LEAST_SPEECH);
        assert_eq!(ear.quiet, 0);
        ear.hear(&[0.0; PAUSE + SMOOTH]);
        assert!(ear.quiet >= PAUSE);
    }

    #[test]
    fn speech_without_a_pause_is_cut_at_its_quietest_part() {
        let mut pcm = vec![0.5; LONGEST];
        pcm[15 * SECOND..15 * SECOND + SECOND / 2].fill(0.01);
        // This one is quieter, but the phrase before it would be short.
        pcm[SECOND..2 * SECOND].fill(0.0);
        let cut = quietest(&pcm);
        assert!(
            (15 * SECOND..15 * SECOND + SECOND / 2).contains(&cut),
            "{cut}"
        );
    }

    /// Real model check: `VIS_SPEECH_MODELS_DIR=<models> VIS_INFER_WAV=<speech wav>`.
    #[test]
    fn a_quiet_voice_has_live_text_and_its_silence_ends_the_dictation() {
        let (Some(dir), Some(wav)) = (
            crate::env_path("VIS_SPEECH_MODELS_DIR"),
            crate::env_path("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let asr = Arc::new(Transcriber::open(&dir).unwrap());
        let mut audio = vec![0.; 3 * SECOND];
        audio.extend(vis_inference_c::read_wav(&wav).unwrap());
        audio.extend(vec![0.; 3 * SECOND]);
        let silence = Some(Duration::from_millis(1500));
        let mut dictation = Dictation::open(asr, None, TranscriptMode::Clean, silence).unwrap();
        // Values without new text while someone speaks.
        let (mut same, mut longest, mut last) = (0, 0, String::new());
        let mut has_ended = false;
        for part in audio.chunks(SECOND / 10) {
            let part: Vec<f32> = part.iter().map(|v| v * 0.03).collect();
            let Event::Dictation {
                text,
                preview,
                speaking,
                ended,
            } = dictation.push(&part).unwrap()
            else {
                panic!("not a dictation");
            };
            let seen = format!("{text} {preview}");
            same = if speaking && seen == last {
                same + 1
            } else {
                0
            };
            longest = longest.max(same);
            last = seen;
            if ended {
                has_ended = true;
                break;
            }
        }
        let Event::Result(result) = dictation.finish().unwrap() else {
            panic!("no result");
        };
        println!("{result:?}");
        assert!(has_ended);
        assert!(longest <= 20, "{longest}");
        assert_eq!(result.text.unwrap(), last.trim());
        assert!(result.words.iter().all(|word| word.start_ms >= 2500));
        assert!(result.words.is_sorted_by_key(|word| word.start_ms));
    }
}
