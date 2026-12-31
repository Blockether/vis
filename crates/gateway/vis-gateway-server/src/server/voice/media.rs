//! Live media moves through bounded queues. The task queue owns turn admission.

mod endpoint;
mod output;
mod record;

use super::{
    Lease,
    socket::{self, Frames, Message},
};
use crate::store::NativeStore;
use endpoint::{Endpoint, Event};
use output::Output;
pub(crate) use output::speech_text;
use record::{Entry, Record};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    future::{pending, poll_fn},
    io,
    sync::Arc,
};
use tokio::{
    io::{AsyncRead, AsyncWrite},
    sync::mpsc,
};
use vis_contract::{
    content::{Block, BlockConversationPhase},
    event::{
        Payload, ViewClosed, ViewClosedLive, ViewOpened, VoiceAdmission, VoiceSpeech,
        VoiceUtterance,
    },
    foreign,
    ids::TurnId,
    steps::StepUserInput,
    turns::TurnStatus,
    voice::{
        EventOutputInterruptedAbort as Abort, EventTaskCancellationStatus,
        EventUtteranceAdmittedStatus as Admitted, EventUtteranceRejectedReason as Rejection,
        VoiceEvent, VoiceEventTaskCancellation, VoiceLimits, VoiceReceipt, VoiceState,
        VoiceStateAgent as Agent, VoiceStateCapture as Capture, VoiceStateOutput as Speech,
        VoiceStateUtterance as Utterance,
    },
};
use vis_gateway_core::{
    Body, Gateway,
    ports::{Inference, LiveUpdate, LiveWork},
    turns::{Call, Operation, Query, Submission},
    voice_pcm::{FRAME_SAMPLES as MAX_FRAME, decode as decode_pcm},
    voice_session::{Control, ControlError, parse_control},
};

const MAX_SAMPLES: u32 = 720_000;
/// Speech that waits for recognition. A slow machine must not lose a part of a long message.
const MAX_INPUTS: usize = 8;
const MAX_ADMISSIONS: usize = 1024;
const MAX_TEXT: usize = 4000;
/// The microphone hears the assistant for this long after its last sample: latency and room echo.
const PLAYBACK_TAIL_MS: u64 = 500;
type Events = Vec<VoiceEvent>;
type Result<T> = std::result::Result<T, Fault>;

#[derive(Debug)]
struct Fault(&'static str, &'static str);
const BAD_MEDIA: Fault = Fault("invalid_media", "The voice message is invalid");
const BAD_CONTROL: Fault = Fault("invalid_control", "The voice control is invalid");
const INPUT_OVERFLOW: Fault = Fault("input_overflow", "Too many unfinished utterances");
const ENGINE_FAILED: Fault = Fault(
    "speech_failed",
    "Live speech failed. The text conversation is still available.",
);

struct Input {
    /// The next sample offset of the capture generation.
    received: u32,
    detector: Option<vis_inference::SpeechDetector>,
    endpoint: Endpoint,
    /// Wall time until which the microphone can hear the assistant.
    audible_until: u64,
    current: Option<(u32, u32)>,
    pending: BTreeMap<u32, Pending>,
    previous: Option<u32>,
    epoch: Option<u32>,
    commands: mpsc::Sender<(u32, LiveWork)>,
}

struct Pending {
    revision: u32,
    epoch: u32,
    /// The output epoch that this utterance interrupted.
    interrupted: Option<u32>,
}

/// Speech that an utterance interrupted. It plays on if that utterance has no words.
struct HeldSpeech {
    epoch: u32,
    turn: String,
    source: String,
    text: String,
}

impl Input {
    fn new(commands: mpsc::Sender<(u32, LiveWork)>, limits: &VoiceLimits) -> Self {
        Self {
            received: 0,
            detector: None,
            endpoint: Endpoint::new(endpoint::Limits::from_contract(limits)),
            audible_until: 0,
            current: None,
            pending: BTreeMap::new(),
            previous: None,
            epoch: None,
            commands,
        }
    }

    fn enqueue(&self, id: u32, work: LiveWork) -> Result<()> {
        self.commands
            .try_send((id, work))
            .map_err(|_| INPUT_OVERFLOW)
    }

    fn finish(&mut self, id: u32) -> Result<()> {
        self.current = None;
        self.enqueue(id, LiveWork::FinishAsr)
    }

    /// A generation change resets the microphone, not ASR jobs already finishing.
    fn reset_capture(&mut self) {
        self.received = 0;
        self.endpoint.reset();
        if let Some(detector) = self.detector.as_mut() {
            detector.reset();
        }
    }

    fn end(&mut self) -> Result<()> {
        match self.current {
            Some((id, _)) => self.finish(id),
            None => Ok(()),
        }
    }
}

struct Media {
    lease: Arc<Lease>,
    gateway: Arc<Gateway>,
    store: Arc<NativeStore>,
    input: Input,
    output: Output,
    turns: BTreeMap<String, Turn>,
    held: Vec<HeldSpeech>,
    views: BTreeMap<String, String>,
    record: Record,
}

struct Turn {
    epoch: u32,
    status: Agent,
    min_iteration: u64,
    sources: BTreeSet<String>,
}

fn control(bytes: &[u8]) -> Result<Control> {
    parse_control(bytes).map_err(|error| match error {
        ControlError::Media => BAD_MEDIA,
        ControlError::Control => BAD_CONTROL,
    })
}

fn state_event(lease: &Lease) -> VoiceEvent {
    VoiceEvent::SessionState {
        state: lease.state(),
    }
}

/// The fields of `value`, for a part of an event that the contract keeps open.
fn error_event(code: &str, message: &str, fatal: bool) -> VoiceEvent {
    VoiceEvent::Error {
        code: code.into(),
        message: message.into(),
        fatal,
    }
}

fn rejected(id: u32, reason: Rejection) -> VoiceEvent {
    VoiceEvent::UtteranceRejected {
        utterance_id: id.into(),
        reason,
    }
}

/// The payload of voice.admission says the same as the receipt.
fn admission(receipt: VoiceReceipt) -> VoiceAdmission {
    VoiceAdmission {
        voice_session_id: receipt.voice_session_id,
        utterance_id: receipt.utterance_id,
        idempotency_key: receipt.idempotency_key,
        text: receipt.text,
        revision: receipt.revision,
        turn_id: receipt.turn_id,
        status: receipt.status,
        error: receipt.error,
        position: None,
        created_at: None,
    }
}

impl Media {
    fn utterance(&self, state: Utterance) {
        self.lease.state.lock().utterance = state;
    }

    fn speech(&self, state: Speech) {
        self.lease.state.lock().output = state;
    }

    /// It takes `&mut self`: the detector in `input` can move to another thread, but not be shared.
    async fn publish(&mut self, payload: Payload) {
        let _ = self
            .gateway
            .services()
            .events
            .publish_view(
                Some(&self.lease.sid),
                self.gateway.ports().clock.wall_ms(),
                payload,
                true,
            )
            .await;
    }

    async fn playback_receipt(&mut self, played: vis_contract::event::VoicePlayback) {
        self.record.receipt(&played);
        self.publish(Payload::VoicePlayback(played)).await;
    }

    async fn abort_output(&mut self, reason: &str, events: &mut Events) {
        self.record.event(&Entry::Aborted {
            reason,
            output_epoch: self.output.epoch(),
        });
        for played in self.output.playback(&self.lease.id, reason) {
            self.playback_receipt(played).await;
        }
        self.output.interrupt();
        {
            let mut state = self.lease.state.lock();
            state.output_epoch = self.output.epoch();
            state.output = if self.lease.speaks {
                Speech::Interrupted
            } else {
                Speech::Muted
            };
        }
        events.push(self.output.abort_event(Abort::Requested));
        events.push(state_event(&self.lease));
    }

    /// Pause detection and its timing together. Unmute starts a fresh sample sequence.
    fn change_capture(&mut self, muted: bool) -> Result<()> {
        self.record.restart_capture();
        self.input.reset_capture();
        if muted {
            self.lease.state.lock().capture = Capture::Muted;
            if let Some((id, _)) = self.input.current {
                self.input.finish(id)?;
            } else if self.input.pending.is_empty() {
                self.utterance(Utterance::Idle);
            }
        } else {
            let mut state = self.lease.state.lock();
            state.capture_generation = state.capture_generation.wrapping_add(1);
            state.capture = Capture::Live;
            state.utterance = Utterance::Idle;
        }
        Ok(())
    }

    async fn command(&mut self, command: Control, events: &mut Events) -> Result<()> {
        self.lease.touch();
        match command {
            Control::Interrupt {
                output_epoch,
                reason,
            } => {
                if output_epoch == self.output.epoch() {
                    self.abort_output(reason.wire(), events).await;
                }
                return Ok(());
            }
            Control::Receipt {
                output_epoch,
                segment_id,
                played,
            } => {
                let voice = &self.lease.id;
                let receipt = self
                    .output
                    .receipt(voice, output_epoch, segment_id, played)?;
                if let Some(played) = receipt {
                    self.playback_receipt(played).await;
                    self.speech(self.output.drained());
                } else {
                    return Ok(());
                }
            }
            Control::MuteInput { muted } => {
                if (self.lease.state.lock().capture == Capture::Muted) == muted {
                    return Ok(());
                }
                self.change_capture(muted)?;
            }
            Control::MuteOutput { muted } => {
                let muted = muted || !self.lease.speaks;
                if muted {
                    self.abort_output("output_muted", events).await;
                }
                self.output.muted = muted;
                self.speech(if muted { Speech::Muted } else { Speech::Idle });
            }
            Control::Cancel { turn_id: id } => {
                if self
                    .turns
                    .get(&id)
                    .is_none_or(|task| task.status != Agent::Running)
                {
                    events.push(error_event(
                        "task_not_owned",
                        "This voice session does not own a running task with that ID.",
                        false,
                    ));
                    return Ok(());
                }
                if cancellation_requested(
                    call(&self.gateway, &self.lease.sid, Operation::Cancel, &id).await,
                ) {
                    if let Some(task) = self.turns.get_mut(&id) {
                        task.status = Agent::Cancelling;
                    }
                    self.refresh_agent();
                    events.push(VoiceEvent::TaskCancellation(VoiceEventTaskCancellation {
                        status: EventTaskCancellationStatus::Requested,
                        message: "Cancellation was requested. Completed actions are not undone. Check the task history.".into(),
                        turn_id: Some(id.into()),
                    }));
                } else {
                    events.push(error_event(
                        "cancel_rejected",
                        "This task cannot be cancelled here. Use the task controls.",
                        false,
                    ));
                    return Ok(());
                }
            }
            Control::Heartbeat {} => (),
            Control::EndSession {} => {
                self.lease.close("user_ended");
                return Ok(());
            }
        }
        events.push(state_event(&self.lease));
        Ok(())
    }

    /// The microphone arrives without pauses. The detector and the endpoint decide where speech is.
    async fn audio(&mut self, bytes: Vec<u8>, events: &mut Events) -> Result<()> {
        let Some((generation, stream, offset, pcm)) = decode_pcm(&bytes) else {
            return Err(BAD_MEDIA);
        };
        if stream != 0 {
            return Err(BAD_MEDIA);
        }
        let is_current = {
            let state = self.lease.state.lock();
            state.capture == Capture::Live && state.capture_generation == generation
        };
        if !is_current || offset < self.input.received {
            return Ok(());
        }
        if offset != self.input.received {
            return Err(Fault("input_discontinuity", "Input audio has a gap"));
        }
        self.input.received = u32::try_from(pcm.len())
            .ok()
            .and_then(|len| offset.checked_add(len))
            .ok_or(Fault(
                "session_limit",
                "Start a new voice session to continue",
            ))?;
        self.lease.touch();
        let Some(detector) = self.input.detector.as_mut() else {
            return Err(Fault(
                "input_not_ready",
                "Wait for local speech preparation",
            ));
        };
        let probabilities = detector.push(&pcm).map_err(|_| ENGINE_FAILED)?;
        let now = self.gateway.ports().clock.wall_ms();
        if self.output.drained() != Speech::Drained {
            self.input.audible_until = now.saturating_add(PLAYBACK_TAIL_MS);
        }
        let playback = now < self.input.audible_until;
        self.record.input(&pcm, playback);
        for event in self.input.endpoint.push(pcm, &probabilities, playback) {
            match event {
                Event::Start => self.open_utterance(events).await?,
                Event::Frame(pcm) => self.feed(pcm)?,
                Event::End => self.end_cut()?,
            }
        }
        Ok(())
    }

    async fn open_utterance(&mut self, events: &mut Events) -> Result<()> {
        let id = self.input.previous.map_or(1, |last| last.wrapping_add(1));
        self.input.previous = Some(id);
        if self.input.current.is_some() || self.input.pending.len() >= MAX_INPUTS {
            self.record.cut_open(id, false);
            // Its frames find no open utterance and drop.
            events.push(rejected(id, Rejection::InputOverflow));
            return Ok(());
        }
        let before = self.output.epoch();
        let interrupted = (self.input.epoch == Some(before)).then_some(before);
        if interrupted.is_some() {
            let unplayed = self.output.unplayed();
            self.held
                .extend(unplayed.map(|(turn, source, text)| HeldSpeech {
                    epoch: before,
                    turn: turn.into(),
                    source: source.into(),
                    text: text.into(),
                }));
            self.abort_output("barge_in", events).await;
        }
        self.input.epoch = Some(self.output.epoch());
        self.input.current = Some((id, 0));
        self.record.cut_open(id, true);
        self.input.pending.insert(
            id,
            Pending {
                epoch: self.output.epoch(),
                revision: 0,
                interrupted,
            },
        );
        self.input.enqueue(
            id,
            LiveWork::OpenAsr {
                session: self.lease.speech_session(),
                language: self.lease.language.clone(),
                engine: self.lease.asr_engine.clone(),
            },
        )?;
        self.utterance(Utterance::Open);
        events.push(VoiceEvent::UtteranceStarted { utterance_id: id });
        events.push(state_event(&self.lease));
        Ok(())
    }

    fn feed(&mut self, pcm: Vec<i16>) -> Result<()> {
        let Some((id, samples)) = self.input.current.as_mut() else {
            return Ok(());
        };
        let offset = *samples;
        *samples = u32::try_from(pcm.len()).map_or(u32::MAX, |len| offset.saturating_add(len));
        if *samples > MAX_SAMPLES {
            return Err(Fault(
                "utterance_too_long",
                "The utterance exceeds the duration limit",
            ));
        }
        let id = *id;
        self.record.cut_frame(id, &pcm);
        self.input.enqueue(id, LiveWork::FeedAsr { offset, pcm })
    }

    async fn input_update(
        &mut self,
        id: u32,
        update: Result<LiveUpdate>,
        events: &mut Events,
    ) -> Result<()> {
        let Some(row) = self.input.pending.get_mut(&id) else {
            return Ok(());
        };
        let update = update.inspect_err(|Fault(code, _)| {
            self.record.event(&Entry::RecognitionFailed {
                utterance_id: id,
                code,
            });
        })?;
        match update {
            LiveUpdate::Partial { text, revision } => {
                if revision > row.revision
                    && !text.trim().is_empty()
                    && text.encode_utf16().count() <= MAX_TEXT
                {
                    row.revision = revision;
                    self.record.partial(id, revision, &text);
                    self.utterance(Utterance::Provisional);
                    events.push(VoiceEvent::Transcript {
                        utterance_id: id,
                        revision,
                        text,
                        r#final: false,
                    });
                    events.push(state_event(&self.lease));
                }
            }
            LiveUpdate::Final { text } => {
                // The get_mut above found this utterance.
                self.record.final_text(id, text.trim());
                if let Some(row) = self.input.pending.remove(&id) {
                    self.admit(id, &row, text.trim(), events).await?;
                }
            }
            LiveUpdate::Unheard => {
                let row = self.input.pending.remove(&id);
                self.record.event(&Entry::Unheard { utterance_id: id });
                self.utterance(Utterance::Rejected);
                events.push(rejected(id, Rejection::TranscriptionFailed));
                if let Some(row) = row {
                    self.resume_speech(&row, events).await?;
                }
                events.push(state_event(&self.lease));
            }
            _ => (),
        }
        Ok(())
    }

    /// Refuse a text or a session that is too long.
    fn check_room(&self, text: &str) -> Result<()> {
        if text.encode_utf16().count() > MAX_TEXT {
            return Err(Fault(
                "transcript_too_long",
                "The transcript exceeds the text limit",
            ));
        }
        if self.lease.receipts.lock().len() >= MAX_ADMISSIONS {
            return Err(Fault(
                "session_limit",
                "Start a new voice session to continue",
            ));
        }
        Ok(())
    }

    async fn admit(
        &mut self,
        id: u32,
        row: &Pending,
        text: &str,
        events: &mut Events,
    ) -> Result<()> {
        if text.is_empty() {
            self.utterance(Utterance::Rejected);
            events.push(rejected(id, Rejection::NoSpeech));
            self.resume_speech(row, events).await?;
        } else {
            self.held.retain(|held| Some(held.epoch) != row.interrupted);
            self.check_room(text)?;
            let revision = row.revision.saturating_add(1);
            let key = format!("voice/{}/{id}", self.lease.id);
            events.push(VoiceEvent::Transcript {
                utterance_id: id,
                revision,
                text: text.into(),
                r#final: true,
            });
            let mut receipt = VoiceReceipt::new(
                self.lease.id.as_str().into(),
                id.into(),
                key.clone(),
                text.into(),
                revision.into(),
            );
            self.publish(Payload::VoiceUtterance(VoiceUtterance {
                voice_session_id: receipt.voice_session_id.clone(),
                utterance_id: receipt.utterance_id,
                idempotency_key: key.clone(),
                text: text.into(),
                revision: receipt.revision,
            }))
            .await;
            match text
                .trim_end_matches(['.', '!', '?'])
                .to_ascii_lowercase()
                .as_str()
            {
                "stop speaking" => {
                    self.abort_output("stop_speech", events).await;
                    return Ok(());
                }
                "end voice mode" => {
                    self.lease.close("user_ended");
                    return Ok(());
                }
                _ => (),
            }
            if !self.lease.live() {
                return Ok(());
            }
            let response = call(
                &self.gateway,
                &self.lease.sid,
                Operation::Submit(Box::new(Submission::spoken(text.into(), key.clone()))),
                "",
            )
            .await;
            let answer: Answer = response.map(foreign::view).unwrap_or_default();
            if let Some(turn) = answer.turn_id {
                let is_queued = answer.status.as_deref() == Some(TurnStatus::Queued.wire());
                let (status, admitted) = if is_queued {
                    (Agent::Queued, Admitted::Queued)
                } else {
                    (Agent::Running, Admitted::Running)
                };
                receipt.turn_id = Some(turn.as_str().into());
                receipt.status = Some(admitted.wire().into());
                self.turns.insert(
                    turn.clone(),
                    Turn {
                        epoch: row.epoch,
                        status,
                        min_iteration: 0,
                        sources: BTreeSet::new(),
                    },
                );
                self.utterance(Utterance::Admitted);
                self.refresh_agent();
                events.push(VoiceEvent::UtteranceAdmitted {
                    utterance_id: id,
                    turn_id: turn.into(),
                    idempotency_key: key,
                    status: admitted,
                });
            } else {
                receipt.error = Some("admission-failed".into());
                self.utterance(Utterance::Rejected);
                events.push(error_event(
                    "admission_rejected",
                    "The task was not admitted. Use the text conversation.",
                    false,
                ));
            }
            self.store
                .put_voice_admission(self.lease.sid.clone(), receipt.clone())
                .await
                .map_err(|_| {
                    Fault(
                        "admission_receipt_failed",
                        "The voice admission receipt could not be stored",
                    )
                })?;
            self.lease.receipts.lock().insert(id, receipt.clone());
            self.publish(Payload::VoiceAdmission(admission(receipt)))
                .await;
        }
        events.push(state_event(&self.lease));
        Ok(())
    }

    fn refresh_agent(&self) {
        if self.lease.live() {
            update_agent(&mut self.lease.state.lock(), &self.turns, &self.views);
        }
    }

    /// A noise is no interruption: give the turns their voice back and play the rest.
    async fn resume_speech(&mut self, row: &Pending, events: &mut Events) -> Result<()> {
        let Some(before) = row.interrupted else {
            return Ok(());
        };
        for task in self.turns.values_mut().filter(|task| task.epoch == before) {
            task.epoch = row.epoch;
        }
        for held in self.held.iter_mut().filter(|held| held.epoch == before) {
            held.epoch = row.epoch;
        }
        // A later utterance interrupted it again and decides about the rest.
        if row.epoch != self.output.epoch() {
            return Ok(());
        }
        for held in std::mem::take(&mut self.held) {
            if held.epoch != self.output.epoch() || self.output.muted {
                continue;
            }
            self.say(&held.turn, &held.text, &held.source, events)
                .await?;
        }
        Ok(())
    }

    async fn speak(
        &mut self,
        turn: &str,
        text: &str,
        source: &str,
        iteration: Option<u64>,
        events: &mut Events,
    ) -> Result<()> {
        let Some(task) = self.turns.get_mut(turn) else {
            self.record
                .speech(turn, source, text, Some("turn_not_owned"));
            return Ok(());
        };
        // The utterance that interrupted this turn is not recognized yet. It can be a noise.
        let is_waiting = task.epoch != self.output.epoch()
            && (self.input.pending.values()).any(|row| row.interrupted == Some(task.epoch));
        let skipped = if task.epoch != self.output.epoch() && !is_waiting {
            Some("stale_epoch")
        } else if task.status == Agent::Terminal {
            Some("turn_terminal")
        } else if iteration.is_some_and(|iteration| iteration < task.min_iteration) {
            Some("stale_iteration")
        } else if self.output.muted {
            Some("output_muted")
        } else if source.trim().is_empty() || source.encode_utf16().count() > 128 {
            Some("bad_source")
        } else if task.sources.contains(source) {
            Some("duplicate_source")
        } else if !speech_text(text) {
            Some("not_speakable_text")
        } else if task.sources.len() >= 256 {
            Some("output_overflow")
        } else {
            None
        };
        self.record.speech(turn, source, text, skipped);
        match skipped {
            Some("output_overflow") => {
                self.output_overflow(events).await;
                return Ok(());
            }
            Some(_) => return Ok(()),
            None => (),
        }
        if is_waiting {
            task.sources.insert(source.into());
            self.held.push(HeldSpeech {
                epoch: task.epoch,
                turn: turn.into(),
                source: source.into(),
                text: text.into(),
            });
            return Ok(());
        }
        self.say(turn, text, source, events).await
    }

    /// Put checked text in the playback queue.
    async fn say(
        &mut self,
        turn: &str,
        text: &str,
        source: &str,
        events: &mut Events,
    ) -> Result<()> {
        let epoch = self.output.epoch();
        let Some(id) = self.output.commit(turn, source, text) else {
            self.record
                .speech(turn, source, text, Some("segment_overflow"));
            self.output_overflow(events).await;
            return Ok(());
        };
        let committed = VoiceEvent::SpeechCommitted {
            output_epoch: epoch,
            segment_id: id,
            turn_id: turn.into(),
            text: text.into(),
            source: source.into(),
        };
        self.record.segment_committed((epoch, id), &committed, text);
        let Some(task) = self.turns.get_mut(turn) else {
            return Ok(());
        };
        task.sources.insert(source.into());
        events.push(committed);
        let speech = VoiceSpeech {
            id: id.into(),
            epoch: epoch.into(),
            turn_id: turn.into(),
            position: None,
            created_at: None,
            source: source.into(),
            generated: 0,
            sent: 0,
            played: 0,
            finished: false,
        };
        self.publish(Payload::VoiceSpeech(speech)).await;
        self.speech(Speech::Committed);
        Ok(())
    }

    /// Closes the open cut, if any, and records where it ended.
    fn end_cut(&mut self) -> Result<()> {
        if let Some((id, _)) = self.input.current {
            self.record.cut_end(id);
        }
        self.input.end()
    }

    async fn output_overflow(&mut self, events: &mut Events) {
        events.push(error_event(
            "output_overflow",
            "Speech is behind. Read the remaining answer as text.",
            false,
        ));
        self.abort_output("output_overflow", events).await;
    }

    async fn turn_event(&mut self, payload: &Payload, events: &mut Events) -> Result<()> {
        let name = payload.kind().wire();
        let turn = payload.turn_id().map(TurnId::as_str).unwrap_or_default();
        let is_owned = self.turns.contains_key(turn);
        match payload {
            Payload::SessionDeleted(_) => self.lease.close("session_deleted"),
            Payload::ViewClose(closed) => {
                let (ViewClosed::Input { view_id, .. }
                | ViewClosed::Live(ViewClosedLive { view_id, .. })) = &**closed;
                self.views.remove(view_id);
            }
            Payload::ViewOpen(opened) => {
                let ViewOpened::Input { view_id, .. } = &**opened else {
                    return Ok(());
                };
                // The event names no turn. A session runs one, so that one asks.
                let Some(owner) = self.lease.state().running_turn_id else {
                    return Ok(());
                };
                self.hold_view(view_id.clone(), owner.as_str())?;
            }
            Payload::StepUpdated(updated) => {
                let step = &updated.step;
                let received = step.user_input.as_deref().unwrap_or_default();
                let steered = task_steered(&mut self.turns, turn, step.position, received);
                if is_owned && let Some(blocks) = &step.presentation_content {
                    self.speak_progress(turn, step.position, blocks, events)
                        .await?;
                }
                if !steered {
                    return Ok(());
                }
            }
            Payload::SpeechCommitted(speech) if is_owned => {
                let at = Some(speech.iteration);
                self.speak(turn, &speech.text, &speech.source, at, events)
                    .await?;
            }
            Payload::SpeechCommitted(speech) => {
                self.skip_speech(turn, name, &speech.text);
                return Ok(());
            }
            Payload::TurnCompleted(_) if !is_owned => {
                self.skip_speech(turn, name, "");
                return Ok(());
            }
            _ if !is_owned => return Ok(()),
            Payload::TurnQueuedDeleted(_) => self.set_agent(turn, Agent::Terminal),
            Payload::TurnStarted(_) => self.set_agent(turn, Agent::Running),
            Payload::SpeechInvalidated(_) => self.abort_turn(turn, name, events).await,
            Payload::TurnFailed(_) | Payload::TurnCancelled(_) | Payload::TurnInterrupted(_) => {
                self.set_agent(turn, Agent::Terminal);
                self.abort_turn(turn, name, events).await;
            }
            Payload::TurnCompleted(end) => {
                self.speak_answer(turn, end.content.clone().unwrap_or_default(), events)
                    .await?;
                self.set_agent(turn, Agent::Terminal);
                self.views.retain(|_, owner| owner != turn);
            }
            _ => return Ok(()),
        }
        self.refresh_agent();
        events.push(state_event(&self.lease));
        Ok(())
    }

    /// The turn waits for the answer of the user.
    fn hold_view(&mut self, view: String, turn: &str) -> Result<()> {
        if self.views.len() >= 32 {
            return Err(Fault(
                "input_view_overflow",
                "Use the conversation to answer pending requests.",
            ));
        }
        self.views.insert(view, turn.into());
        Ok(())
    }

    fn skip_speech(&mut self, turn: &str, source: &str, text: &str) {
        self.record
            .speech(turn, source, text, Some("turn_not_owned"));
    }

    fn set_agent(&mut self, turn: &str, status: Agent) {
        if let Some(task) = self.turns.get_mut(turn) {
            task.status = status;
        }
    }

    async fn abort_turn(&mut self, turn: &str, reason: &str, events: &mut Events) {
        self.held.retain(|held| held.turn != turn);
        let task = self.turns.get(turn);
        if task.is_some_and(|task| task.epoch == self.output.epoch()) {
            self.abort_output(reason, events).await;
        }
    }

    async fn speak_progress(
        &mut self,
        turn: &str,
        position: u64,
        blocks: &[Block],
        events: &mut Events,
    ) -> Result<()> {
        for block in blocks {
            if let Block::Conversation {
                id,
                phase: BlockConversationPhase::Progress,
                text,
            } = block
            {
                let source = format!("presentation:{id}");
                self.speak(turn, text, &source, Some(position), events)
                    .await?;
            }
        }
        Ok(())
    }

    async fn speak_remaining(
        &mut self,
        turn: &str,
        index: usize,
        phase: BlockConversationPhase,
        text: &str,
        source: &str,
        events: &mut Events,
    ) -> Result<()> {
        let words = if phase == BlockConversationPhase::Answer
            && let Some(task) = self.turns.get(turn)
        {
            crate::turns::voice::remaining(index, text, &task.sources)
        } else {
            text
        };
        if words.is_empty() {
            return Ok(());
        }
        self.speak(turn, words, source, None, events).await
    }

    async fn speak_answer(
        &mut self,
        turn: &str,
        content: Vec<Block>,
        events: &mut Events,
    ) -> Result<()> {
        // A plain answer has no separate spoken version. Never override explicit silence.
        if let [Block::Prose { markdown, .. }] = content.as_slice()
            && speech_text(markdown)
        {
            return self
                .speak(turn, markdown, "final:prose", None, events)
                .await;
        }
        let mut answer = false;
        let mut conversation = false;
        let mut silent = false;
        let mut unavailable = false;
        for (index, block) in content.into_iter().enumerate() {
            match block {
                Block::Conversation {
                    id, phase, text, ..
                } => {
                    conversation = true;
                    answer |= phase == BlockConversationPhase::Answer;
                    let source = format!("presentation:{id}");
                    self.speak_remaining(turn, index, phase, &text, &source, events)
                        .await?;
                }
                Block::Silence { .. } => silent = true,
                Block::Error(error) => {
                    unavailable |= error.code == "presentation_unavailable";
                }
                Block::Visual { .. }
                | Block::Prose { .. }
                | Block::Speech { .. }
                | Block::Code(_)
                | Block::Tool(_)
                | Block::Reasoning(_)
                | Block::Attachment { .. }
                | Block::Notice { .. } => {}
            }
        }
        if unavailable || !(answer || !conversation && silent) {
            let text = "The spoken reply is unavailable. Please check the text answer.";
            self.speak(turn, text, "final:missing-speech", None, events)
                .await?;
        }
        Ok(())
    }
}

fn update_agent(
    state: &mut VoiceState,
    turns: &BTreeMap<String, Turn>,
    views: &BTreeMap<String, String>,
) {
    let has = |status| turns.values().any(|task| task.status == status);
    let mut running = turns
        .iter()
        .filter(|(_, task)| task.status == Agent::Running);
    state.running_turn_id = None;
    state.agent = if has(Agent::Cancelling) {
        Agent::Cancelling
    } else if let Some((id, _)) = running.next() {
        // A new admission can race the previous task's terminal event. Never guess its ID.
        if running.next().is_none() {
            state.running_turn_id = Some(id.as_str().into());
        }
        if views.values().any(|owner| owner == id) {
            Agent::WaitingForInput
        } else {
            Agent::Running
        }
    } else if has(Agent::Queued) {
        Agent::Queued
    } else if turns.is_empty() {
        Agent::Idle
    } else {
        Agent::Terminal
    };
}

/// Move the voice of the messages that a step received to the turn of that step.
fn task_steered(
    turns: &mut BTreeMap<String, Turn>,
    active: &str,
    position: u64,
    received: &[StepUserInput],
) -> bool {
    let mut epoch = None;
    for id in received.iter().map(|row| row.queued_turn_id.as_str()) {
        if id != active
            && let Some(input) = turns.get_mut(id).filter(|row| row.status == Agent::Queued)
        {
            input.status = Agent::Terminal;
            epoch = Some(epoch.map_or(input.epoch, |previous: u32| previous.max(input.epoch)));
        }
    }
    let Some(epoch) = epoch else { return false };
    // A text turn can consume our input without granting us playback or cancellation.
    let Some(task) = turns
        .get_mut(active)
        .filter(|task| task.status == Agent::Running)
    else {
        return true;
    };
    task.epoch = task.epoch.max(epoch);
    task.min_iteration = task.min_iteration.max(position);
    true
}

/// What this file reads of an answer of the turn host.
#[derive(Default, serde::Deserialize)]
struct Answer {
    #[serde(default, deserialize_with = "foreign::filled")]
    turn_id: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    status: Option<String>,
}

fn cancellation_requested(response: Option<Value>) -> bool {
    let answer: Answer = response.map(foreign::view).unwrap_or_default();
    answer.status.as_deref() == Some(Agent::Cancelling.wire())
}

async fn call(gateway: &Gateway, sid: &str, op: Operation, tid: &str) -> Option<Value> {
    let service = gateway.services();
    let session = service.store.session_get(sid.into()).await.ok().flatten()?;
    if matches!(op, Operation::Submit(_)) && session.session.archived_at.is_some() {
        return None;
    }
    let response = service
        .turns
        .call(Call {
            op,
            session,
            turn_id: tid.into(),
            query: Query::default(),
        })
        .await
        .ok()?;
    if !(200..300).contains(&response.status) {
        return None;
    }
    if let Body::Bytes(bytes) = response.body {
        serde_json::from_slice(&bytes).ok()
    } else {
        Some(Value::Null)
    }
}

fn asr_id(lease: &Lease, id: u32) -> String {
    format!("{}/{id}", lease.id)
}

/// Wait until the lease closes. No guard of the channel lives on after the wait.
async fn ended(
    closed: &mut tokio::sync::watch::Receiver<Option<(&'static str, tokio::time::Instant)>>,
) {
    drop(closed.wait_for(Option::is_some).await);
}

async fn asr(
    lease: Arc<Lease>,
    port: Arc<dyn Inference>,
    mut input: mpsc::Receiver<(u32, LiveWork)>,
    updates: mpsc::Sender<(u32, Result<LiveUpdate>)>,
) {
    let mut close = lease.closed.subscribe();
    let mut active = None;
    loop {
        let (id, command) = tokio::select! {
            () = ended(&mut close) => break,
            command = input.recv() => match command { Some(command) => command, None => break },
        };
        let opening = matches!(command, LiveWork::OpenAsr { .. });
        let finishing = matches!(command, LiveWork::FinishAsr | LiveWork::Abort);
        let owner = asr_id(&lease, id);
        let work = port.live(owner.clone(), command);
        tokio::pin!(work);
        let work = tokio::select! {
            () = ended(&mut close) => {
                let _ = tokio::join!(&mut work, port.live(owner.clone(), LiveWork::Abort));
                // Opening can finish after the first abort checked the cache.
                if opening { let _ = port.live(owner, LiveWork::Abort).await; }
                active = None;
                break;
            }
            result = &mut work => result,
        };
        if opening && work.is_ok() {
            active = Some(id)
        }
        if finishing {
            active = None
        }
        let Ok(mut stream) = work else {
            let _ = updates.send((id, Err(ENGINE_FAILED))).await;
            break;
        };
        while let Some(update) = poll_fn(|cx| stream.as_mut().poll_next(cx)).await {
            if updates
                .send((id, update.map_err(|_| ENGINE_FAILED)))
                .await
                .is_err()
            {
                break;
            }
        }
    }
    if let Some(id) = active {
        let _ = port.live(asr_id(&lease, id), LiveWork::Abort).await;
    }
}

pub(super) async fn run(
    io: impl AsyncRead + AsyncWrite + Unpin,
    lease: Arc<Lease>,
    port: Arc<vis_inference::NativeInference>,
    gateway: Arc<Gateway>,
    store: Arc<NativeStore>,
    record: Option<std::path::PathBuf>,
) {
    let loaded = gateway.services().events.load_session(&lease.sid).await;
    let Ok(Some(loaded)) = loaded else {
        lease.close("session_deleted");
        return;
    };
    let (inputs, jobs) = mpsc::channel(MAX_INPUTS * (MAX_SAMPLES as usize / MAX_FRAME + 3));
    let (updates, mut outputs) = mpsc::channel(16);
    let asr = tokio::spawn(asr(lease.clone(), port.clone(), jobs, updates));
    let mut closed = lease.closed.subscribe();
    let mut frames = Frames::default();
    let (mut read, mut write) = tokio::io::split(io);
    let mut subscription = {
        let events = &gateway.services().events;
        events.hub().subscribe_raw(
            (lease.sid.clone(), events.cursor(&lease.sid)),
            gateway.ports().clock.wall_ms(),
            None,
        )
    };
    drop(loaded);
    let mut media = Media {
        lease: lease.clone(),
        gateway,
        store,
        input: Input::new(inputs, &lease.limits),
        output: Output::new(!lease.speaks),
        turns: BTreeMap::new(),
        held: Vec::new(),
        views: BTreeMap::new(),
        record: Record::open(
            record.as_deref(),
            &lease.sid,
            &lease.id,
            &lease.capabilities,
        ),
    };
    let mut events = Events::new();
    let prepare = port.prepare_live(
        lease.asr_engine.is_none(),
        lease.speaks && lease.tts_engine.is_none(),
    );
    tokio::pin!(prepare);
    let prepared = loop {
        let result = tokio::select! {
            () = ended(&mut closed) => break false,
            _ = tokio::time::sleep_until(lease.deadline.get()) => { lease.close("lease_expired"); break false; },
            result = &mut prepare => {
                let result = result.and_then(|()| port.speech_detector()).map(|detector| media.input.detector = Some(detector));
                if result.is_err() {
                    media.record.event(&Entry::PreparationFailed);
                    let _ = send(&mut write, &error_event("preparation_failed", "Local speech is not ready", true)).await;
                    lease.close("preparation_failed");
                }
                break result.is_ok();
            },
            incoming = frames.next(&mut read) => match incoming {
                Ok(Message::Text(bytes)) => match control(&bytes) {
                    Ok(command) => media.command(command, &mut events).await,
                    Err(error) => Err(error),
                },
                Ok(Message::Audio(_)) => Err(Fault("input_not_ready", "Wait for local speech preparation")),
                Ok(Message::Ping(bytes)) => {
                    if socket::send(&mut write, 10, &bytes).await.is_err() { break false }
                    Ok(())
                }
                Ok(Message::Pong) => Ok(()),
                Ok(Message::Close(_)) => break false,
                Err(error) if error.kind() == io::ErrorKind::InvalidData => Err(BAD_MEDIA),
                Err(_) => break false,
            },
        };
        if let Err(Fault(code, message)) = result {
            let _ = send(&mut write, &error_event(code, message, true)).await;
            lease.close(code);
            break false;
        }
        if drain_events(&mut write, &mut events).await.is_err() {
            break false;
        }
    };
    let ready = VoiceEvent::SessionReady {
        state: lease.state(),
        capabilities: lease.capabilities.clone(),
        limits: lease.limits,
    };
    if prepared && send(&mut write, &ready).await.is_ok() {
        loop {
            let io = tokio::select! {
                () = ended(&mut closed) => break,
                _ = tokio::time::sleep_until(lease.deadline.get()) => { lease.close("lease_expired"); break; },
                incoming = frames.next(&mut read) => match incoming {
                    Ok(Message::Text(bytes)) => match control(&bytes) {
                        Ok(message) => media.command(message, &mut events).await,
                        Err(error) => Err(error),
                    },
                    Ok(Message::Audio(bytes)) => media.audio(bytes, &mut events).await,
                    Ok(Message::Ping(bytes)) => {
                        if socket::send(&mut write, 10, &bytes).await.is_err() { break }
                        Ok(())
                    }
                    Ok(Message::Pong) => Ok(()),
                    Ok(Message::Close(_)) => break,
                    Err(error) if error.kind() == io::ErrorKind::InvalidData => Err(BAD_MEDIA),
                    Err(_) => break,
                },
                update = outputs.recv() => match update {
                    Some((id, update)) => media.input_update(id, update, &mut events).await,
                    None => Err(ENGINE_FAILED),
                },
                event = poll_fn(|cx| subscription.poll_event(cx, media.gateway.ports().clock.wall_ms())) => match event {
                    Some(event) => media.turn_event(event.payload(), &mut events).await,
                    None => Err(Fault("event_overflow", "The voice connection is too slow")),
                },
                update = media.output.next(&port, &lease) => {
                    match update {
                        Ok(output::Update::Aborted(event)) => {
                            media.record.event(&Entry::AbortAcknowledged(&event));
                            events.push(*event);
                            Ok(())
                        }
                        Ok(output::Update::Pcm(pcm)) => {
                            if let Some((epoch, segment, _, samples)) = decode_pcm(&pcm) {
                                media.record.segment_pcm(epoch, segment, &samples);
                            }
                            media.speech(Speech::Synthesizing);
                            if socket::send(&mut write, 2, &pcm).await.is_err() { break }
                            Ok(())
                        }
                        Ok(output::Update::Finished { segment, samples, receipt }) => {
                            let epoch = media.output.epoch();
                            media.record.segment_finished((epoch, segment), receipt.as_ref());
                            events.push(VoiceEvent::OutputFinished {
                                output_epoch: epoch,
                                segment_id: segment,
                                sample_count: samples,
                            });
                            if let Some(played) = receipt {
                                media.playback_receipt(played).await;
                                media.speech(media.output.drained());
                                events.push(state_event(&lease));
                            }
                            Ok(())
                        }
                        Err(error) => Err(error),
                    }
                },
            };
            if let Err(Fault(code, message)) = io {
                media.record.event(&Entry::Fault { code, message });
                let _ = send(&mut write, &error_event(code, message, true)).await;
                lease.close(code);
                break;
            }
            if drain_events(&mut write, &mut events).await.is_err() {
                break;
            }
        }
    }
    lease.close("connection_closed");
    let reason = closed
        .borrow_and_update()
        .as_ref()
        .map_or("connection_closed", |(reason, _)| *reason);
    for played in media.output.playback(&lease.id, reason) {
        media.playback_receipt(played).await;
    }
    media.output.interrupt();
    media.record.close(reason);
    let _ = send(
        &mut write,
        &VoiceEvent::SessionClosed {
            reason: reason.into(),
        },
    )
    .await;
    let code = if reason == "user_ended" {
        1000u16
    } else {
        1011u16
    };
    let mut close = code.to_be_bytes().to_vec();
    close.extend_from_slice(reason.as_bytes());
    let _ = socket::send(&mut write, 8, &close).await;
    drop(outputs);
    drop(media);
    let _ = asr.await;
}

async fn drain_events(
    write: &mut (impl AsyncWrite + Unpin),
    events: &mut Events,
) -> io::Result<()> {
    for event in events.drain(..) {
        send(write, &event).await?;
    }
    Ok(())
}

async fn send(write: &mut (impl AsyncWrite + Unpin), event: &VoiceEvent) -> io::Result<()> {
    socket::send(write, 1, &vis_codec::json::to_vec(event)?).await
}

#[cfg(test)]
mod tests {
    use super::super::Registry;
    use super::*;
    use serde_json::json;
    use vis_contract::event::TurnStarted;
    use vis_gateway_core::{
        Config, Ports,
        ports::{LiveReadiness, Readiness},
        services::{LiveKind, LiveStart, LiveTalk, VoiceMedia},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };

    /// A voice session without sound, on an empty gateway.
    async fn voice(sid: &str, tts: Option<&'static str>) -> Media {
        let registry = Registry::default();
        let start = LiveStart {
            session: sid.into(),
            kind: LiveKind::Talk(LiveTalk::default()),
            origin: None,
            readiness: LiveReadiness {
                asr: true,
                tts,
                detector: true,
                ..LiveReadiness::default()
            },
        };
        let row = registry.start(start).await.unwrap();
        let id = row.voice_session_id.as_str();
        let lease = registry.get(sid, id).unwrap();
        let ports = Ports {
            clock: Arc::new(ManualClock::new(1)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        };
        let store = NativeStore::start(":memory:".into(), std::env::temp_dir()).unwrap();
        Media {
            input: Input::new(mpsc::channel(2).0, &lease.limits),
            output: Output::new(!lease.speaks),
            lease,
            gateway: Arc::new(Gateway::new(Config::default(), ports, Readiness::Ready)),
            store: Arc::new(store.0),
            turns: BTreeMap::new(),
            held: Vec::new(),
            views: BTreeMap::new(),
            record: Record::default(),
        }
    }

    #[tokio::test]
    async fn the_voice_session_waits_while_its_turn_asks_the_user() {
        let sid = "00000000-0000-0000-0000-000000000001";
        let mut media = voice(sid, Some("pokka-local")).await;
        let task = Turn {
            epoch: 0,
            status: Agent::Queued,
            min_iteration: 0,
            sources: BTreeSet::new(),
        };
        media.turns.insert("turn".into(), task);
        let started = Payload::TurnStarted(TurnStarted::new("turn".into()).into());
        let mut view = vis_testkit::load_fixture("view")["input"].clone();
        view["id"] = json!("question");
        let open = json!({"kind":"input","view_id":"question","view":view});
        let open = Payload::read(vis_events::Kind::ViewOpen, &open).unwrap();
        let close = json!({"kind":"input","view_id":"question","result":{"reason":"submitted"}});
        let close = Payload::read(vis_events::Kind::ViewClose, &close).unwrap();
        for (payload, agent) in [
            (started, Agent::Running),
            (open, Agent::WaitingForInput),
            (close, Agent::Running),
        ] {
            let sent = media.turn_event(&payload, &mut Events::new()).await;
            assert!(sent.is_ok());
            assert_eq!(media.lease.state().agent, agent, "{payload:?}");
        }
    }

    // User report: voice asked for a speech model when GigaAM alone was installed.
    #[tokio::test]
    async fn a_gateway_without_speech_keeps_the_output_muted() {
        let sid = "00000000-0000-0000-0000-000000000002";
        let mut media = voice(sid, None).await;
        assert_eq!(media.lease.state().output, Speech::Muted);
        assert!(!media.lease.capabilities.engines.tts.available);
        assert!(media.output.muted);
        let unmute = Control::MuteOutput { muted: false };
        assert!(media.command(unmute, &mut Events::new()).await.is_ok());
        assert!(media.output.muted);
        assert_eq!(media.lease.state().output, Speech::Muted);
    }

    /// Start an utterance and give it this final text.
    async fn hear(media: &mut Media, text: &str) -> Events {
        let mut events = Events::new();
        media.open_utterance(&mut events).await.unwrap();
        media.input.current = None;
        let id = media.input.previous.unwrap();
        let text = text.into();
        let last = media.input_update(id, Ok(LiveUpdate::Final { text }), &mut events);
        last.await.unwrap();
        events
    }

    fn spoken(events: &Events) -> Vec<String> {
        let text = |event: &VoiceEvent| match event {
            VoiceEvent::SpeechCommitted { text, .. } => Some(text.clone()),
            _ => None,
        };
        events.iter().filter_map(text).collect()
    }

    #[tokio::test]
    async fn final_voice_answer_only_reads_the_unstreamed_tail() {
        let mut media = voice("00000000-0000-0000-0000-000000000005", Some("pokka-local")).await;
        media.turns.insert(
            "turn".into(),
            Turn {
                epoch: 0,
                status: Agent::Running,
                min_iteration: 0,
                sources: BTreeSet::new(),
            },
        );
        let mut read = crate::turns::voice::stream("turn".into(), 1);
        let mut events = Events::new();
        for part in read(r#"{"type":"conversation","phase":"answer","text":"Jasne. Jasne. Got"#) {
            let event = Payload::SpeechCommitted(part);
            media.turn_event(&event, &mut events).await.unwrap();
            media.turn_event(&event, &mut events).await.unwrap();
        }
        assert_eq!(spoken(&events), ["Jasne.", "Jasne."]);
        let answer = Block::Conversation {
            id: "answer".into(),
            phase: BlockConversationPhase::Answer,
            text: "Jasne. Jasne. Gotowe.".into(),
        };
        media
            .speak_answer("turn", vec![answer], &mut events)
            .await
            .unwrap();
        assert_eq!(spoken(&events), ["Jasne.", "Jasne.", "Gotowe."]);
    }

    #[tokio::test]
    async fn voice_reads_step_progress_once_before_the_answer() {
        use vis_contract::{
            event::StepUpdated,
            steps::{Step, StepStatus},
        };
        let mut media = voice("00000000-0000-0000-0000-000000000005", Some("pokka-local")).await;
        media.turns.insert(
            "turn".into(),
            Turn {
                epoch: 0,
                status: Agent::Running,
                min_iteration: 0,
                sources: BTreeSet::new(),
            },
        );
        let mut step = Step::new("turn:1".into(), 1, 1, StepStatus::Running, vec![]);
        step.presentation_content = Some(vec![Block::Conversation {
            id: "progress".into(),
            phase: BlockConversationPhase::Progress,
            text: "Checking the logs.".into(),
        }]);
        let update = Payload::StepUpdated(Box::new(StepUpdated::new("turn".into(), step)));
        let mut events = Events::new();
        for _ in 0..2 {
            media.turn_event(&update, &mut events).await.unwrap();
        }
        assert_eq!(spoken(&events), ["Checking the logs."]);
        let answer = Block::Prose {
            id: "answer".into(),
            markdown: "All clear.".into(),
        };
        media
            .speak_answer("turn", vec![answer], &mut events)
            .await
            .unwrap();
        assert_eq!(spoken(&events), ["Checking the logs.", "All clear."]);
    }

    // User report: Vis spoke only from the middle of the answer.
    #[tokio::test]
    async fn a_noise_does_not_silence_the_running_answer() {
        let sid = "00000000-0000-0000-0000-000000000003";
        let mut media = voice(sid, Some("pokka-local")).await;
        let (commands, _jobs) = mpsc::channel(64);
        media.input = Input::new(commands, &media.lease.limits);
        media.input.epoch = Some(0);
        let task = Turn {
            epoch: 0,
            status: Agent::Running,
            min_iteration: 0,
            sources: BTreeSet::new(),
        };
        media.turns.insert("turn".into(), task);
        let mut events = Events::new();
        media
            .speak("turn", "One.", "a", None, &mut events)
            .await
            .unwrap();
        // The text that comes while the noise is not recognized waits for the result.
        media.open_utterance(&mut events).await.unwrap();
        media.input.current = None;
        events.clear();
        media
            .speak("turn", "Two.", "b", None, &mut events)
            .await
            .unwrap();
        assert!(spoken(&events).is_empty());
        let end = LiveUpdate::Final { text: " ".into() };
        media.input_update(1, Ok(end), &mut events).await.unwrap();
        assert_eq!(spoken(&events), ["One.", "Two."]);
        assert_eq!(spoken(&hear(&mut media, "").await), ["One.", "Two."]);
        // Real words stop the answer for good.
        assert!(spoken(&hear(&mut media, "Stop speaking.").await).is_empty());
        assert!(spoken(&hear(&mut media, "").await).is_empty());
        let mut late = Events::new();
        media
            .speak("turn", "Three.", "c", None, &mut late)
            .await
            .unwrap();
        assert!(spoken(&late).is_empty());
    }

    // User report: a long message lost its later parts on a busy machine.
    #[tokio::test]
    async fn speech_waits_for_a_slow_recognizer() {
        let sid = "00000000-0000-0000-0000-000000000004";
        let mut media = voice(sid, None).await;
        assert_eq!(media.lease.limits.max_pending_utterances, MAX_INPUTS as u64);
        let (commands, _jobs) = mpsc::channel(64);
        media.input = Input::new(commands, &media.lease.limits);
        for count in 1..=MAX_INPUTS + 1 {
            media.open_utterance(&mut Events::new()).await.unwrap();
            media.input.current = None;
            assert_eq!(media.input.pending.len(), count.min(MAX_INPUTS));
        }
    }

    #[test]
    fn unmute_keeps_pending_finals() {
        let (tx, mut rx) = mpsc::channel(2);
        let mut input = Input::new(tx, &vis_gateway_core::ports::LiveReadiness::limits());
        input.pending.insert(
            1,
            Pending {
                epoch: 0,
                revision: 1,
                interrupted: None,
            },
        );
        input.current = Some((1, 120));
        input.end().unwrap();
        input.reset_capture();
        assert!(matches!(rx.try_recv(), Ok((1, LiveWork::FinishAsr))));
        assert!(input.pending.contains_key(&1));
    }

    #[test]
    fn cancellation_requires_a_running_task() {
        assert!(!cancellation_requested(Some(
            json!({"accepted":false,"reason":"not_running"})
        )));
        assert!(cancellation_requested(Some(json!({"status":"cancelling"}))));
    }

    #[test]
    fn steering_transfers_only_owned_voice_rows_to_the_current_epoch() {
        let task = |epoch, status| Turn {
            epoch,
            status,
            min_iteration: 0,
            sources: BTreeSet::new(),
        };
        let mut turns = BTreeMap::from([
            ("running".into(), task(1, Agent::Running)),
            ("spoken".into(), task(4, Agent::Queued)),
            ("other".into(), task(5, Agent::Queued)),
        ]);
        let sent = |id: &str| StepUserInput::new(id.into(), String::new());
        let received = [sent("spoken"), sent("spoken"), sent("external")];
        let external = [sent("other")];
        assert!(task_steered(&mut turns, "external", 2, &external));
        assert!(!turns.contains_key("external"));
        assert_eq!(turns["other"].status, Agent::Terminal);
        assert!(task_steered(&mut turns, "running", 3, &received));
        assert_eq!(turns["running"].epoch, 4);
        assert_eq!(turns["running"].min_iteration, 3);
        assert_eq!(turns["spoken"].status, Agent::Terminal);
        assert_eq!(turns["other"].status, Agent::Terminal);
        assert!(!task_steered(&mut turns, "running", 3, &received));
        let mut state = vis_gateway_core::voice_session::initial_state("voice", false);
        update_agent(&mut state, &turns, &BTreeMap::new());
        assert_eq!(state.agent, Agent::Running);
        assert_eq!(state.running_turn_id, Some("running".into()));
        turns.get_mut("running").unwrap().status = Agent::Terminal;
        update_agent(&mut state, &turns, &BTreeMap::new());
        assert_eq!(state.agent, Agent::Terminal);
        assert_eq!(state.running_turn_id, None);
    }
}
