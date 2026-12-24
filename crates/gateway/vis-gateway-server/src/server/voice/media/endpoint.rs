//! Finds utterances in the microphone stream. The detector gives the speech probability of each 10 ms;
//! this module decides where an utterance starts and ends.

use serde::Deserialize;
use serde_json::Value;
use std::collections::VecDeque;
use vis_gateway_core::voice_pcm::FRAME_SAMPLES;

/// Smoothed probability that counts as speech: the FireRedVAD default.
const SPEECH: f32 = 0.5;
/// While the assistant speaks, the echo that the canceller lets through must not start an utterance.
const PLAYBACK_SPEECH: f32 = 0.8;
/// During playback, speech must also last this many times longer to start an utterance.
const PLAYBACK_BAR: usize = 2;
/// Probabilities averaged before the threshold: 50 ms, the FireRedVAD default.
const SMOOTH: usize = 5;

#[derive(Debug, PartialEq, Eq)]
pub(super) enum Event {
    Start,
    Frame(Vec<i16>),
    End,
}

/// The part of the wire limits that finds an utterance.
#[derive(Deserialize)]
struct Wire {
    sample_rate: u64,
    preroll_ms: u64,
    min_speech_ms: u64,
    endpoint_silence_ms: u64,
    max_utterance_ms: u64,
}

/// Wire limits from `contract/schema/voice.json`, in samples.
#[derive(Clone, Copy, Debug)]
pub(super) struct Limits {
    preroll: usize,
    min_speech: usize,
    endpoint_silence: usize,
    max_utterance: usize,
}

impl Limits {
    #[expect(
        clippy::expect_used,
        reason = "the limits are compiled in from the contract and a test reads them"
    )]
    pub(super) fn from_contract(limits: &Value) -> Self {
        let limits = Wire::deserialize(limits).expect("voice limits");
        let samples = |ms: u64| {
            let samples = limits.sample_rate.saturating_mul(ms) / 1000;
            usize::try_from(samples).expect("voice limit fits")
        };
        Self {
            preroll: samples(limits.preroll_ms),
            min_speech: samples(limits.min_speech_ms),
            endpoint_silence: samples(limits.endpoint_silence_ms),
            max_utterance: samples(limits.max_utterance_ms),
        }
    }
}

#[derive(Debug)]
pub(super) struct Endpoint {
    limits: Limits,
    recent: VecDeque<f32>,
    speaking: bool,
    preroll: VecDeque<Vec<i16>>,
    active: bool,
    speech: usize,
    quiet: usize,
    duration: usize,
}

impl Endpoint {
    pub(super) fn new(limits: Limits) -> Self {
        Self {
            limits,
            recent: VecDeque::with_capacity(SMOOTH),
            speaking: false,
            preroll: VecDeque::new(),
            active: false,
            speech: 0,
            quiet: 0,
            duration: 0,
        }
    }

    pub(super) fn reset(&mut self) {
        *self = Self::new(self.limits);
    }

    /// `probabilities` are the detector values the frame completed. `playback` says that the
    /// microphone can hear the assistant.
    pub(super) fn push(
        &mut self,
        frame: Vec<i16>,
        probabilities: &[f32],
        playback: bool,
    ) -> Vec<Event> {
        let bar = if playback && !self.active {
            PLAYBACK_BAR
        } else {
            1
        };
        self.hear(
            probabilities,
            if bar > 1 { PLAYBACK_SPEECH } else { SPEECH },
        );
        if self.active {
            self.listen(frame)
        } else {
            self.wait(frame, bar)
        }
    }

    fn hear(&mut self, probabilities: &[f32], threshold: f32) {
        for &p in probabilities {
            if self.recent.len() == SMOOTH {
                self.recent.pop_front();
            }
            self.recent.push_back(p);
        }
        if !probabilities.is_empty() {
            let count = u8::try_from(self.recent.len()).map_or(f32::MAX, f32::from);
            let mean = self.recent.iter().sum::<f32>() / count;
            self.speaking = mean >= threshold;
        }
    }

    /// Keeps the lead before speech and opens an utterance when speech lasts long enough.
    fn wait(&mut self, frame: Vec<i16>, bar: usize) -> Vec<Event> {
        let len = frame.len();
        let speech = self.limits.min_speech.saturating_mul(bar);
        // Keep the same lead before the speech for each bar.
        let lead = self
            .limits
            .preroll
            .saturating_sub(self.limits.min_speech)
            .saturating_add(speech);
        self.preroll.push_back(frame);
        while self.preroll.iter().map(Vec::len).sum::<usize>() > lead.max(len) {
            self.preroll.pop_front();
        }
        self.speech = if self.speaking {
            self.speech.saturating_add(len)
        } else {
            0
        };
        if self.speech < speech {
            return Vec::new();
        }
        self.active = true;
        self.quiet = 0;
        self.duration = self.preroll.iter().map(Vec::len).sum();
        let mut events = vec![Event::Start];
        events.extend(self.preroll.drain(..).map(Event::Frame));
        events
    }

    /// Passes the frame on and ends the utterance after silence or at the length limit.
    fn listen(&mut self, frame: Vec<i16>) -> Vec<Event> {
        self.duration = self.duration.saturating_add(frame.len());
        self.quiet = if self.speaking {
            0
        } else {
            self.quiet.saturating_add(frame.len())
        };
        let mut events = vec![Event::Frame(frame)];
        // The next frame must still fit the limit.
        if self.quiet >= self.limits.endpoint_silence
            || self.duration.saturating_add(FRAME_SAMPLES) > self.limits.max_utterance
        {
            events.push(Event::End);
            let speaking = self.speaking;
            let recent = std::mem::take(&mut self.recent);
            self.reset();
            // Speech that reaches the length limit goes on in the next utterance.
            self.recent = recent;
            self.speaking = speaking;
        }
        events
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const FRAME: usize = 480;

    fn endpoint() -> Endpoint {
        Endpoint::new(Limits::from_contract(
            &vis_gateway_core::ports::LiveReadiness::limits(),
        ))
    }

    /// Feeds frames of one probability and returns the events in order, by kind and length.
    fn feed(endpoint: &mut Endpoint, frames: usize, p: f32, playback: bool) -> Vec<String> {
        (0..frames)
            .flat_map(|_| endpoint.push(vec![0; FRAME], &[p, p], playback))
            .map(|event| match event {
                Event::Start => "start".into(),
                Event::Frame(pcm) => format!("{}", pcm.len()),
                Event::End => "end".into(),
            })
            .collect()
    }

    #[test]
    fn speech_opens_with_its_lead_and_silence_ends_it() {
        let mut endpoint = endpoint();
        assert!(feed(&mut endpoint, 50, 0.1, false).is_empty());
        // Smoothing takes 20 ms, then 120 ms of speech starts; the 200 ms lead includes it.
        let events = feed(&mut endpoint, 7, 0.9, false);
        assert_eq!(events.first().map(String::as_str), Some("start"));
        assert_eq!(events.len(), 1 + 10);
        // Smoothing keeps 50 ms of speech, then 1100 ms of quiet ends the utterance.
        let events = feed(&mut endpoint, 60, 0.1, false);
        assert_eq!(events.last().map(String::as_str), Some("end"));
        assert_eq!(events.len(), 57);
        assert!(feed(&mut endpoint, 10, 0.1, false).is_empty());
    }

    #[test]
    fn echo_during_playback_needs_more_evidence() {
        let mut endpoint = endpoint();
        assert!(feed(&mut endpoint, 50, 0.7, true).is_empty());
        assert!(
            feed(&mut endpoint, 11, 0.95, true)
                .iter()
                .all(|e| e != "start")
        );
        assert_eq!(feed(&mut endpoint, 1, 0.95, true)[0], "start");
    }

    #[test]
    fn long_speech_splits_at_the_limit_and_goes_on() {
        let mut endpoint = endpoint();
        let events = feed(&mut endpoint, 1600, 0.9, false);
        let ends = events.iter().filter(|e| *e == "end").count();
        assert_eq!(ends, 1);
        let first = events
            .iter()
            .take_while(|e| *e != "end")
            .filter_map(|e| e.parse::<usize>().ok())
            .sum::<usize>();
        assert_eq!(first, 720_000);
        assert_eq!(events.iter().filter(|e| *e == "start").count(), 2);
    }
}
