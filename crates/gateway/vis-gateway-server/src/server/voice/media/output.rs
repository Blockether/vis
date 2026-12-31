//! One ordered playback window. Queued audio belongs to exactly one epoch.

use super::{ENGINE_FAILED, Fault, Lease, MAX_FRAME, Result, pending, poll_fn};
use std::collections::VecDeque;
use tokio::sync::oneshot;
use vis_contract::{
    event::VoicePlayback,
    voice::{EventOutputInterruptedAbort as Abort, VoiceEvent, VoiceStateOutput},
};
use vis_gateway_core::{
    ports::{LiveUpdate, LiveUpdates},
    voice_pcm,
};
use vis_inference::NativeInference;

const CREDIT: u32 = 24_000;
const MAX_SEGMENTS: usize = 8;

struct Segment {
    id: u32,
    turn: String,
    source: String,
    text: String,
    generated: u32,
    sent: u32,
    played: u32,
    finished: bool,
}

impl Segment {
    fn receipt(&self, voice: &str, epoch: u32, reason: &str) -> VoicePlayback {
        VoicePlayback::new(
            voice.into(),
            self.id.into(),
            self.turn.as_str().into(),
            epoch.into(),
            self.generated.into(),
            self.played.into(),
            reason.into(),
        )
    }
}

#[derive(Default)]
pub(super) struct Output {
    epoch: u32,
    next_id: u32,
    pub(super) muted: bool,
    segments: VecDeque<Segment>,
    completion: Option<oneshot::Receiver<()>>,
    aborting: bool,
    stream: Option<LiveUpdates>,
    held: Option<Vec<i16>>,
}

pub(super) enum Update {
    Pcm(Vec<u8>),
    Finished {
        segment: u32,
        samples: u32,
        receipt: Option<VoicePlayback>,
    },
    Aborted(Box<VoiceEvent>),
}

pub(crate) fn speech_text(text: &str) -> bool {
    let lower = text.to_ascii_lowercase();
    !text.trim().is_empty() && text.encode_utf16().count() <= 400
        && !text.contains(['`', '<', '>', '[', ']', '{', '}', '|', '*', '#'])
        && !text.chars().any(|c| matches!(c, '\u{0000}'..='\u{0008}' | '\u{000b}' | '\u{000c}' | '\u{000e}'..='\u{001f}'))
        && !["http://", "https://", "www."].into_iter().any(|part| lower.contains(part))
}

impl Output {
    pub(super) fn new(muted: bool) -> Self {
        Self {
            muted,
            ..Self::default()
        }
    }

    pub(super) fn epoch(&self) -> u32 {
        self.epoch
    }

    pub(super) fn drained(&self) -> VoiceStateOutput {
        if self.segments.is_empty() {
            VoiceStateOutput::Drained
        } else {
            VoiceStateOutput::Committed
        }
    }

    pub(super) fn interrupt(&mut self) {
        self.epoch = self.epoch.wrapping_add(1);
        self.segments.clear();
        // Dropping the bounded stream releases a writer blocked on playback.
        self.stream = None;
        self.held = None;
        self.aborting = true;
    }

    pub(super) fn abort_event(&self, abort: Abort) -> VoiceEvent {
        VoiceEvent::OutputInterrupted {
            output_epoch: self.epoch,
            abort,
        }
    }

    pub(super) fn playback(&self, voice: &str, reason: &str) -> Vec<VoicePlayback> {
        self.segments
            .iter()
            .filter(|segment| segment.generated != 0 || segment.played != 0)
            .map(|segment| segment.receipt(voice, self.epoch, reason))
            .collect()
    }

    /// The turn, source and text of each segment that did not play to its end.
    pub(super) fn unplayed(&self) -> impl Iterator<Item = (&str, &str, &str)> {
        self.segments
            .iter()
            .map(|row| (row.turn.as_str(), row.source.as_str(), row.text.as_str()))
    }

    /// Queue the text. The value is the ID of its segment.
    pub(super) fn commit(&mut self, turn: &str, source: &str, text: &str) -> Option<u32> {
        if self.segments.len() >= MAX_SEGMENTS {
            return None;
        }
        let id = self.next_id;
        self.next_id = self.next_id.wrapping_add(1);
        self.segments.push_back(Segment {
            id,
            turn: turn.into(),
            source: source.into(),
            text: text.into(),
            generated: 0,
            sent: 0,
            played: 0,
            finished: false,
        });
        Some(id)
    }

    pub(super) fn receipt(
        &mut self,
        voice: &str,
        epoch: u32,
        id: u32,
        played: u32,
    ) -> Result<Option<VoicePlayback>> {
        if epoch != self.epoch {
            return Ok(None);
        }
        let Some(segment) = self.segments.iter_mut().find(|segment| segment.id == id) else {
            return Ok(None);
        };
        if played < segment.played || played > segment.sent {
            return Err(Fault(
                "invalid_receipt",
                "Playback positions are inconsistent",
            ));
        }
        segment.played = played;
        Ok(self.take_drained(voice, id))
    }

    fn take_drained(&mut self, voice: &str, id: u32) -> Option<VoicePlayback> {
        let index = self
            .segments
            .iter()
            .position(|s| s.id == id && s.finished && s.played == s.sent)?;
        Some(
            self.segments
                .remove(index)?
                .receipt(voice, self.epoch, "drained"),
        )
    }

    async fn wait_abort(&mut self) -> Result<VoiceEvent> {
        if let Some(done) = &mut self.completion {
            done.await.map_err(|_| ENGINE_FAILED)?;
        }
        self.completion = None;
        self.aborting = false;
        Ok(self.abort_event(Abort::Acknowledged))
    }

    fn next_sentence(&self) -> Option<usize> {
        self.segments
            .iter()
            .position(|s| !s.finished && !self.muted)
    }

    // Synthesis can run ahead, but all sentences share one second of playback credit.
    fn credit(&self) -> u32 {
        self.segments.iter().fold(CREDIT, |left, s| {
            left.saturating_sub(s.sent.saturating_sub(s.played))
        })
    }

    pub(super) async fn next(&mut self, port: &NativeInference, lease: &Lease) -> Result<Update> {
        if self.aborting {
            return self
                .wait_abort()
                .await
                .map(|event| Update::Aborted(event.into()));
        }
        let credit = self.credit();
        let Some(segment) = self.next_sentence().and_then(|i| self.segments.get_mut(i)) else {
            return pending().await;
        };
        if self.stream.is_none() {
            let (updates, done) = port
                .start_live_speech(segment.text.clone(), lease.tts_engine.clone())
                .map_err(|_| ENGINE_FAILED)?;
            self.stream = Some(updates);
            self.completion = Some(done);
        }
        if self.held.is_none() {
            let Some(stream) = self.stream.as_mut() else {
                return Err(ENGINE_FAILED);
            };
            match poll_fn(|cx| stream.as_mut().poll_next(cx)).await {
                Some(Ok(LiveUpdate::Pcm { pcm })) if !pcm.is_empty() && pcm.len() <= MAX_FRAME => {
                    segment.generated += pcm.len() as u32;
                    self.held = Some(pcm);
                }
                Some(Ok(LiveUpdate::Done)) => {
                    self.stream = None;
                    self.completion = None;
                    segment.finished = true;
                    let (segment, samples) = (segment.id, segment.sent);
                    return Ok(Update::Finished {
                        segment,
                        samples,
                        receipt: self.take_drained(&lease.id, segment),
                    });
                }
                _ => return Err(ENGINE_FAILED),
            }
        }
        let Some(pcm) = self.held.as_ref() else {
            return Err(ENGINE_FAILED);
        };
        if pcm.len() as u32 > credit {
            return pending().await;
        }
        let bytes = voice_pcm::encode(self.epoch, segment.id, segment.sent, pcm);
        segment.sent += pcm.len() as u32;
        self.held = None;
        Ok(Update::Pcm(bytes))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn output_rejects_bad_receipts_and_invalidates_epochs() {
        let mut output = Output::default();
        assert_eq!(output.commit("turn", "answer", "Hello."), Some(0));
        assert!(output.receipt("voice", 0, 0, 1).is_err());
        output.interrupt();
        assert_eq!(output.epoch(), 1);
        assert_eq!(output.commit("turn", "answer", "Goodbye."), Some(1));
        assert!(output.receipt("voice", 0, 1, 1).unwrap().is_none());
    }

    #[test]
    fn synthesize_next_sentence_while_first_is_playing() {
        let mut output = Output::default();
        output.commit("turn", "one", "First.").unwrap();
        output.commit("turn", "two", "Second.").unwrap();
        let first = output.segments.front_mut().unwrap();
        first.sent = CREDIT;
        first.finished = true;
        assert_eq!(output.next_sentence(), Some(1));
        assert_eq!(output.credit(), 0);
        assert!(output.receipt("voice", 0, 0, 480).unwrap().is_none());
        assert_eq!(output.credit(), 480);
        assert!(output.receipt("voice", 0, 0, CREDIT).unwrap().is_some());
        assert_eq!(output.next_sentence(), Some(0));
        assert_eq!(output.credit(), CREDIT);
    }

    #[test]
    fn stop_acknowledgement_waits_for_native_exit() {
        use std::{
            future::Future,
            task::{Context, Poll, Waker},
        };
        let (worker, completion) = oneshot::channel();
        let mut output = Output {
            completion: Some(completion),
            ..Output::default()
        };
        output.interrupt();
        assert_eq!(output.epoch(), 1);
        {
            let mut abort = std::pin::pin!(output.wait_abort());
            assert!(
                abort
                    .as_mut()
                    .poll(&mut Context::from_waker(Waker::noop()))
                    .is_pending()
            );
        }
        // If another stop arrived while the worker was exiting, acknowledge the latest epoch.
        output.interrupt();
        worker.send(()).unwrap();
        let mut abort = std::pin::pin!(output.wait_abort());
        let Poll::Ready(Ok(event)) = abort.as_mut().poll(&mut Context::from_waker(Waker::noop()))
        else {
            panic!("expected a completed abort");
        };
        let acknowledged = VoiceEvent::OutputInterrupted {
            output_epoch: 2,
            abort: Abort::Acknowledged,
        };
        assert_eq!(event, acknowledged);
    }

    #[test]
    fn immutable_speech_is_not_markup_or_a_url() {
        assert!(speech_text("Ready to continue."));
        for invalid in [
            "",
            " ",
            "[link]",
            "HTTP://example.com",
            "www.example.com",
            "plain*text",
        ] {
            assert!(!speech_text(invalid), "{invalid}");
        }
    }
}
