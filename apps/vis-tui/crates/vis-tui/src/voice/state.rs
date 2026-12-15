//! The reducer has no audio, clock, terminal, or gateway I/O.

use super::recordings::Recording;
use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeSet;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct VoiceOwner {
    pub session_id: String,
    pub tab_key: String,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Level {
    Info,
    Warn,
    Error,
    Success,
}

impl Level {
    pub(crate) fn role(self) -> &'static str {
        match self {
            Self::Info => "footer-spinner-fg",
            Self::Warn => "footer-warning-fg",
            Self::Error => "footer-error-fg",
            Self::Success => "footer-fg-strong",
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize)]
pub struct Status {
    pub text: String,
    pub level: Level,
}

#[derive(Clone, Debug, Default)]
struct Slot {
    status: Option<Status>,
    sequence: u64,
    expires: Option<u64>,
}

impl Slot {
    fn set(&mut self, sequence: u64, text: impl Into<String>, level: Level) {
        self.status = Some(Status {
            text: text.into(),
            level,
        });
        self.sequence = sequence;
        self.expires = None;
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RecordingPicker {
    pub session_id: String,
    /// Newest first, as displayed in the list host.
    pub entries: Vec<Recording>,
}

impl RecordingPicker {
    pub const TITLE: &str = "Recordings";
    pub const ENTER_LABEL: &str = "play";

    pub fn rows(&self) -> impl Iterator<Item = (&str, &str)> {
        self.entries
            .iter()
            .map(|entry| (entry.filename.as_str(), entry.source.description()))
    }
}

#[derive(Debug, Default)]
pub struct VoiceState {
    next_id: u64,
    now_ms: u64,
    sequence: u64,
    active: Option<String>,
    armed: BTreeSet<String>,
    capture: Option<Capture>,
    speaker: Option<(u64, SoundKind)>,
    input_status: Slot,
    output_status: Slot,
    conversation_status: Slot,
    picker: Option<RecordingPicker>,
    notification: Slot,
}

impl VoiceState {
    pub fn status(&self) -> Option<&Status> {
        [
            &self.input_status,
            &self.output_status,
            &self.conversation_status,
        ]
        .into_iter()
        .filter(|s| s.status.is_some() && s.expires.is_none_or(|expires| self.now_ms < expires))
        .max_by_key(|s| s.sequence)
        .and_then(|s| s.status.as_ref())
    }

    pub(crate) fn next_tick_ms(&self) -> Option<u64> {
        let recording = self
            .capture
            .as_ref()
            .and_then(|capture| match capture.phase {
                CapturePhase::Recording { since } => {
                    let elapsed = self.now_ms.saturating_sub(since);
                    Some(self.now_ms.saturating_add(1000 - elapsed % 1000))
                }
                _ => None,
            });
        [
            &self.input_status,
            &self.output_status,
            &self.conversation_status,
            &self.notification,
        ]
        .into_iter()
        .filter_map(|slot| slot.expires.filter(|at| *at > self.now_ms))
        .chain(recording)
        .min()
    }

    pub fn now_ms(&self) -> u64 {
        self.now_ms
    }

    pub fn notification(&self) -> Option<&Status> {
        self.notification.status.as_ref().filter(|_| {
            self.notification
                .expires
                .is_none_or(|expires| self.now_ms < expires)
        })
    }

    pub fn picker(&self) -> Option<&RecordingPicker> {
        self.picker.as_ref()
    }
    pub fn recording(&self) -> bool {
        self.capture
            .as_ref()
            .is_some_and(|c| matches!(c.phase, CapturePhase::Recording { .. }))
    }
    pub fn armed(&self, tab_key: &str) -> bool {
        self.armed.contains(tab_key)
    }

    fn id(&mut self) -> u64 {
        self.next_id += 1;
        self.next_id
    }

    fn sync_conversation(&mut self) {
        self.conversation_status = Slot::default();
        if self
            .active
            .as_ref()
            .is_some_and(|id| self.armed.contains(id))
        {
            self.conversation_status
                .set(self.sequence, "◉ Voice conversation", Level::Info);
        }
    }

    fn stop_playback(&mut self, effects: &mut Vec<VoiceEffect>) {
        if self.speaker.take().is_some() {
            self.output_status = Slot::default();
            effects.push(VoiceEffect::StopPlayback {
                generation: self.id(),
            });
        }
    }

    fn play(
        &mut self,
        session_id: String,
        entry: Recording,
        hint: String,
        effects: &mut Vec<VoiceEffect>,
    ) {
        self.stop_playback(effects);
        let id = self.id();
        self.speaker = Some((id, SoundKind::Recording));
        self.output_status.set(
            self.sequence,
            format!("◌ Loading {}", entry.filename),
            Level::Info,
        );
        effects.push(VoiceEffect::Play {
            id,
            session_id,
            entry,
            hint,
        });
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum SoundKind {
    Speech,
    Recording,
}

#[derive(Debug)]
struct Capture {
    id: u64,
    owner: VoiceOwner,
    engine: Option<String>,
    phase: CapturePhase,
    /// Text already handed to the composer while the recording continued.
    dictated: String,
    /// Progress note appended to the recording label, such as a model download.
    notice: Option<String>,
}

#[derive(Debug)]
enum CapturePhase {
    Starting { pending: Option<Stop> },
    Recording { since: u64 },
    Finishing(Stop),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Stop {
    Transcribe,
    Cancel,
}

#[derive(Debug)]
pub enum VoiceMsg {
    SetActive(Option<String>),
    CloseTab(String),
    ToggleConversation(String),
    ToggleCapture {
        owner: Option<VoiceOwner>,
        engine: Option<String>,
    },
    StartCapture {
        owner: Option<VoiceOwner>,
        engine: Option<String>,
    },
    StopCapture,
    CancelCapture,
    Tick(u64),
    CaptureStarted {
        id: u64,
        result: Result<(), String>,
    },
    CaptureStopped {
        id: u64,
        result: Result<(), String>,
    },
    JobProgress {
        id: u64,
        job: Value,
    },
    Transcript {
        id: u64,
        result: Result<String, String>,
    },
    /// A transcribed chunk, shown in the composer while the recording continues.
    Partial {
        id: u64,
        text: String,
    },
    /// One chunk was the whole recording, so the composer already holds its text.
    Dictated {
        id: u64,
        result: Result<(), String>,
    },
    PlayRecordings {
        session_id: String,
        oldest_first: Vec<Recording>,
        binding: String,
    },
    PickRecording {
        index: usize,
        binding: String,
    },
    ClosePicker,
    /// The caller supplies the Markdown answer of a completed human turn.
    Answer {
        owner: VoiceOwner,
        text: String,
        engine: Option<String>,
        voice_id: Option<String>,
    },
    PlaybackProgress {
        id: u64,
        status: String,
    },
    PlaybackEnded {
        id: u64,
        result: Result<(), String>,
    },
    StopPlayback,
}

#[derive(Clone, Debug)]
pub enum VoiceEffect {
    Notify {
        text: String,
        level: Level,
        ttl_ms: Option<u64>,
    },
    Append {
        owner: VoiceOwner,
        text: String,
        auto_submit: bool,
    },
    StartCapture {
        id: u64,
        owner: VoiceOwner,
        engine: Option<String>,
    },
    FinishCapture {
        id: u64,
        owner: VoiceOwner,
        engine: Option<String>,
        transcribe: bool,
    },
    Play {
        id: u64,
        session_id: String,
        entry: Recording,
        hint: String,
    },
    Speak {
        id: u64,
        owner: VoiceOwner,
        text: String,
        engine: Option<String>,
        voice_id: Option<String>,
    },
    StopPlayback {
        generation: u64,
    },
    /// Replace the text this recording owns in the composer; an empty text removes it.
    Dictate {
        owner: VoiceOwner,
        id: u64,
        text: String,
    },
    /// Replace the previewed text with the transcript of the whole recording. Words a person
    /// edited are kept, and the transcript is dropped rather than repeated after them.
    Revise {
        owner: VoiceOwner,
        id: u64,
        text: String,
    },
    /// Send the draft a dictation has already written into the composer.
    Submit {
        owner: VoiceOwner,
    },
}

fn notify(
    effects: &mut Vec<VoiceEffect>,
    text: impl Into<String>,
    level: Level,
    ttl_ms: Option<u64>,
) {
    effects.push(VoiceEffect::Notify {
        text: text.into(),
        level,
        ttl_ms,
    });
}

fn start(
    state: &mut VoiceState,
    owner: Option<VoiceOwner>,
    engine: Option<String>,
    effects: &mut Vec<VoiceEffect>,
) {
    if let Some(capture) = &state.capture {
        let text = if matches!(capture.phase, CapturePhase::Finishing(Stop::Transcribe)) {
            "Voice is still transcribing the previous recording"
        } else {
            "Voice recording is already running"
        };
        notify(effects, text, Level::Warn, None);
        return;
    }
    let Some(owner) = owner.filter(|owner| !owner.session_id.trim().is_empty()) else {
        notify(
            effects,
            "Voice is available once this session is ready",
            Level::Warn,
            None,
        );
        return;
    };
    state.stop_playback(effects);
    let id = state.id();
    state.capture = Some(Capture {
        id,
        owner: owner.clone(),
        engine: engine.clone(),
        phase: CapturePhase::Starting { pending: None },
        dictated: String::new(),
        notice: None,
    });
    effects.push(VoiceEffect::StartCapture { id, owner, engine });
}

fn stop(state: &mut VoiceState, action: Stop, effects: &mut Vec<VoiceEffect>) {
    if let Some(capture) = &mut state.capture {
        match &mut capture.phase {
            CapturePhase::Starting { pending } => {
                *pending = Some(action);
                return;
            }
            CapturePhase::Recording { .. } => {}
            CapturePhase::Finishing(Stop::Cancel) => return,
            CapturePhase::Finishing(Stop::Transcribe) => {
                notify(
                    effects,
                    if action == Stop::Cancel {
                        "Speech transcription cannot be cancelled"
                    } else {
                        "Voice is still transcribing the previous recording"
                    },
                    Level::Warn,
                    None,
                );
                return;
            }
        }
        capture.phase = CapturePhase::Finishing(action);
        if action == Stop::Cancel {
            state.input_status = Slot::default();
            if !capture.dictated.trim().is_empty() {
                effects.push(VoiceEffect::Dictate {
                    owner: capture.owner.clone(),
                    id: capture.id,
                    text: String::new(),
                });
                capture.dictated.clear();
            }
        }
        effects.push(VoiceEffect::FinishCapture {
            id: capture.id,
            owner: capture.owner.clone(),
            engine: capture.engine.clone(),
            transcribe: action == Stop::Transcribe,
        });
    } else if action == Stop::Cancel {
        state.input_status = Slot::default();
        notify(effects, "Voice recording cancelled", Level::Info, None);
    } else {
        notify(effects, "Voice recording is not running", Level::Warn, None);
    }
}

pub fn update(state: &mut VoiceState, msg: VoiceMsg) -> Vec<VoiceEffect> {
    state.sequence += 1;
    let mut effects = Vec::new();
    match msg {
        VoiceMsg::SetActive(tab_key) => {
            state.active = tab_key;
            state.sync_conversation();
        }
        VoiceMsg::CloseTab(tab_key) => {
            state.armed.remove(&tab_key);
            if state.active.as_deref() == Some(&tab_key) {
                state.active = None;
                state.sync_conversation();
            }
        }
        VoiceMsg::ToggleConversation(tab_key) => {
            let armed = if state.armed.remove(&tab_key) {
                false
            } else {
                state.armed.insert(tab_key);
                true
            };
            state.sync_conversation();
            notify(
                &mut effects,
                if armed {
                    "Voice conversation on - answers are spoken here"
                } else {
                    "Voice conversation off"
                },
                Level::Info,
                Some(1500),
            );
            if !armed {
                state.stop_playback(&mut effects);
            }
        }
        VoiceMsg::ToggleCapture { owner, engine } => {
            if state
                .capture
                .as_ref()
                .is_some_and(|c| !matches!(c.phase, CapturePhase::Finishing(_)))
            {
                stop(state, Stop::Transcribe, &mut effects);
            } else {
                start(state, owner, engine, &mut effects);
            }
        }
        VoiceMsg::StartCapture { owner, engine } => start(state, owner, engine, &mut effects),
        VoiceMsg::StopCapture => stop(state, Stop::Transcribe, &mut effects),
        VoiceMsg::CancelCapture => stop(state, Stop::Cancel, &mut effects),
        VoiceMsg::Tick(now) => {
            state.now_ms = state.now_ms.max(now);
            let label = match &state.capture {
                Some(Capture {
                    phase: CapturePhase::Recording { since },
                    notice,
                    ..
                }) => Some(recording_label(state.now_ms, *since, notice.as_deref())),
                _ => None,
            };
            if let Some(text) = label
                && state
                    .input_status
                    .status
                    .as_ref()
                    .is_none_or(|s| s.text != text)
            {
                state.input_status.set(state.sequence, text, Level::Warn);
            }
        }
        VoiceMsg::CaptureStarted { id, result } => {
            if let Some(capture) = state.capture.as_mut().filter(|c| c.id == id)
                && let CapturePhase::Starting { pending } = capture.phase
            {
                match result {
                    Ok(()) => {
                        capture.phase = CapturePhase::Recording {
                            since: state.now_ms,
                        };
                        capture.dictated.clear();
                        capture.notice = None;
                        state
                            .input_status
                            .set(state.sequence, "● Recording 00:00", Level::Warn);
                        if let Some(action) = pending {
                            stop(state, action, &mut effects);
                        }
                    }
                    Err(error) => {
                        state.capture = None;
                        state.input_status = Slot::default();
                        notify(
                            &mut effects,
                            format!("Voice cannot record: {error}"),
                            Level::Error,
                            None,
                        );
                    }
                }
            }
        }
        VoiceMsg::CaptureStopped { id, result } => {
            if let Some(capture) = state.capture.as_ref().filter(|c| c.id == id)
                && let CapturePhase::Finishing(action) = capture.phase
            {
                if let Err(error) = result {
                    state.capture = None;
                    state.input_status = Slot::default();
                    notify(
                        &mut effects,
                        format!("Voice recording failed: {error}"),
                        Level::Error,
                        None,
                    );
                } else if action == Stop::Cancel {
                    state.capture = None;
                    state.input_status = Slot::default();
                    notify(&mut effects, "Voice recording cancelled", Level::Info, None);
                } else {
                    state
                        .input_status
                        .set(state.sequence, "● Sending to gateway...", Level::Info);
                }
            }
        }
        VoiceMsg::JobProgress { id, job } => {
            if transcribing(state, id) {
                state
                    .input_status
                    .set(state.sequence, progress_label(&job), Level::Info);
            } else if let Some(capture) = state.capture.as_mut().filter(|capture| capture.id == id)
                && let CapturePhase::Recording { since } = &capture.phase
            {
                capture.notice = Some(progress_note(&job));
                let text = recording_label(state.now_ms, *since, capture.notice.as_deref());
                state.input_status.set(state.sequence, text, Level::Warn);
            }
        }
        VoiceMsg::Transcript { id, result } => {
            if transcribing(state, id)
                && let Some(capture) = state.capture.take()
            {
                state.input_status = Slot::default();
                match result {
                    Ok(text) if text.trim().is_empty() => notify(
                        &mut effects,
                        "Voice produced no audible text",
                        Level::Warn,
                        None,
                    ),
                    Ok(text) => {
                        let auto_submit = state.active.as_deref() == Some(&capture.owner.tab_key)
                            && state.armed(&capture.owner.tab_key);
                        let previewed = !capture.dictated.trim().is_empty();
                        if previewed {
                            // The preview already holds these words, so the whole recording
                            // rewrites them where they stand instead of adding them again.
                            effects.push(VoiceEffect::Revise {
                                owner: capture.owner.clone(),
                                id,
                                text,
                            });
                            if auto_submit {
                                effects.push(VoiceEffect::Submit {
                                    owner: capture.owner,
                                });
                            }
                        } else {
                            effects.push(VoiceEffect::Append {
                                owner: capture.owner,
                                text,
                                auto_submit,
                            });
                        }
                        notify(
                            &mut effects,
                            "✓ Voice appended to input",
                            Level::Success,
                            None,
                        );
                    }
                    Err(error) => {
                        state
                            .input_status
                            .set(state.sequence, "○ Voice failed", Level::Error);
                        state.input_status.expires = Some(state.now_ms.saturating_add(3000));
                        notify(
                            &mut effects,
                            format!("Voice failed: {error}"),
                            Level::Error,
                            None,
                        );
                    }
                }
            }
        }
        VoiceMsg::Partial { id, text } => {
            if let Some(capture) = state.capture.as_mut().filter(|capture| capture.id == id) {
                let text = text.trim();
                let live = !text.is_empty()
                    && !matches!(capture.phase, CapturePhase::Finishing(Stop::Cancel));
                if live {
                    if !capture.dictated.is_empty() {
                        capture.dictated.push(' ');
                    }
                    capture.dictated.push_str(text);
                    capture.notice = None;
                    effects.push(VoiceEffect::Dictate {
                        owner: capture.owner.clone(),
                        id,
                        text: capture.dictated.clone(),
                    });
                }
            }
        }
        VoiceMsg::Dictated { id, result } => {
            if transcribing(state, id)
                && let Some(capture) = state.capture.take()
            {
                state.input_status = Slot::default();
                match result {
                    Ok(()) if capture.dictated.trim().is_empty() => notify(
                        &mut effects,
                        "Voice produced no audible text",
                        Level::Warn,
                        None,
                    ),
                    Ok(()) => {
                        if state.active.as_deref() == Some(&capture.owner.tab_key)
                            && state.armed(&capture.owner.tab_key)
                        {
                            effects.push(VoiceEffect::Submit {
                                owner: capture.owner,
                            });
                        }
                        notify(
                            &mut effects,
                            "✓ Voice appended to input",
                            Level::Success,
                            None,
                        );
                    }
                    Err(error) => {
                        state
                            .input_status
                            .set(state.sequence, "○ Voice failed", Level::Error);
                        state.input_status.expires = Some(state.now_ms.saturating_add(3000));
                        notify(
                            &mut effects,
                            format!("Voice failed: {error}"),
                            Level::Error,
                            None,
                        );
                    }
                }
            }
        }
        VoiceMsg::PlayRecordings {
            session_id,
            mut oldest_first,
            binding,
        } => {
            if matches!(state.speaker, Some((_, SoundKind::Recording))) {
                state.stop_playback(&mut effects);
            } else {
                match oldest_first.len() {
                    0 => notify(
                        &mut effects,
                        "No recordings in this session",
                        Level::Info,
                        Some(2000),
                    ),
                    1 => state.play(
                        session_id,
                        oldest_first.pop().expect("one recording"),
                        format!("{binding} stops"),
                        &mut effects,
                    ),
                    _ => {
                        oldest_first.reverse();
                        state.picker = Some(RecordingPicker {
                            session_id,
                            entries: oldest_first,
                        });
                    }
                }
            }
        }
        VoiceMsg::PickRecording { index, binding } => {
            if let Some(picker) = state.picker.take()
                && let Some(entry) = picker.entries.get(index)
            {
                state.play(
                    picker.session_id,
                    entry.clone(),
                    format!("{binding} stops"),
                    &mut effects,
                );
            }
        }
        VoiceMsg::ClosePicker => state.picker = None,
        VoiceMsg::Answer {
            owner,
            text,
            engine,
            voice_id,
        } => {
            let text = super::speech_text(&text);
            if !text.trim().is_empty() && state.armed(&owner.tab_key) {
                state.stop_playback(&mut effects);
                let id = state.id();
                state.speaker = Some((id, SoundKind::Speech));
                state
                    .output_status
                    .set(state.sequence, "◉ Speaking", Level::Info);
                effects.push(VoiceEffect::Speak {
                    id,
                    owner,
                    text,
                    engine,
                    voice_id,
                });
            }
        }
        VoiceMsg::PlaybackProgress { id, status } => {
            if state.speaker.is_some_and(|(current, _)| id == current) {
                state.output_status.set(state.sequence, status, Level::Info);
            }
        }
        VoiceMsg::PlaybackEnded { id, result } => {
            if let Some((current, kind)) = state.speaker
                && current == id
            {
                state.speaker = None;
                state.output_status = Slot::default();
                if let Err(error) = result {
                    let prefix = match kind {
                        SoundKind::Speech => "Voice cannot speak",
                        SoundKind::Recording => "Vis cannot play the recording",
                    };
                    notify(
                        &mut effects,
                        format!("{prefix}: {error}"),
                        Level::Error,
                        None,
                    );
                }
            }
        }
        VoiceMsg::StopPlayback => state.stop_playback(&mut effects),
    }
    for effect in &effects {
        if let VoiceEffect::Notify {
            text,
            level,
            ttl_ms,
        } = effect
        {
            state.notification.set(state.sequence, text, *level);
            state.notification.expires = Some(state.now_ms.saturating_add(ttl_ms.unwrap_or(3000)));
        }
    }
    effects
}

/// Recording label with the elapsed time and the live progress note.
fn recording_label(now_ms: u64, since: u64, notice: Option<&str>) -> String {
    let elapsed = now_ms.saturating_sub(since) / 1000;
    let mut text = format!("● Recording {:02}:{:02}", elapsed / 60, elapsed % 60);
    if let Some(notice) = notice {
        text.push_str(" · ");
        text.push_str(notice);
    }
    text
}

/// The progress label without its leading dot, for use beside the recording label.
fn progress_note(value: &Value) -> String {
    progress_label(value)
        .trim_start_matches('●')
        .trim_start()
        .to_owned()
}

fn transcribing(state: &VoiceState, id: u64) -> bool {
    state
        .capture
        .as_ref()
        .is_some_and(|c| c.id == id && matches!(c.phase, CapturePhase::Finishing(Stop::Transcribe)))
}

fn progress_label(value: &Value) -> String {
    let percent = value["progress"]
        .as_i64()
        .or_else(|| value["progress"].as_f64().map(|n| n as i64));
    match value["phase"].as_str() {
        Some("preparing" | "downloading" | "unpacking") => percent.filter(|&n| n > 0).map_or_else(
            || "● Preparing voice engine...".into(),
            |n| format!("● Preparing voice engine {n}%"),
        ),
        Some("done") => "● Transcribing 100%".into(),
        Some("transcribing") | None => percent.map_or_else(
            || "● Transcribing...".into(),
            |n| format!("● Transcribing {n}%"),
        ),
        Some(_) => "● Transcribing...".into(),
    }
}
