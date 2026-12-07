use serde_json::{Map, Value, json};

pub type Fields = Map<String, Value>;

macro_rules! event_kinds {
    ($($kind:ident => ($wire:literal, $payload:literal, $stream:literal, $terminal:literal),)*) => {
        #[derive(Clone, Copy, Debug, Eq, PartialEq)]
        pub enum Kind { $($kind,)* }

        impl Kind {
            pub const ALL: &[Self] = &[$(Self::$kind,)*];

            pub const fn name(self) -> &'static str {
                match self { $(Self::$kind => $wire,)* }
            }

            pub fn from_name(name: &str) -> Option<Self> {
                match name { $($wire => Some(Self::$kind),)* _ => None }
            }

            pub const fn payload_schema(self) -> &'static str {
                match self { $(Self::$kind => $payload,)* }
            }

            pub const fn is_turn_stream(self) -> bool {
                match self { $(Self::$kind => $stream,)* }
            }

            pub const fn is_terminal(self) -> bool {
                match self { $(Self::$kind => $terminal,)* }
            }
        }
    };
}

// Contract: session_event_type in gateway.json.
event_kinds! {
    BlockActivity => ("block.activity", "block_activity_payload", true, false),
    BlockOutput => ("block.output", "block_output_payload", true, false),
    BlockPreview => ("block.preview", "block_preview_payload", true, false),
    BlockStarted => ("block.started", "block_started_payload", true, false),
    ContentBlockCompleted => ("content.block.completed", "content_block_completed_payload", true, false),
    ContentBlockDelta => ("content.block.delta", "content_block_delta_payload", true, false),
    ContentBlockStarted => ("content.block.started", "content_block_started_payload", true, false),
    ContextUpdated => ("context.updated", "context_updated_payload", false, false),
    EventElided => ("event.elided", "event_elided_payload", false, false),
    ExtensionsReloaded => ("extensions.reloaded", "extensions_reloaded_payload", false, false),
    IterationCompleted => ("iteration.completed", "iteration_completed_payload", true, false),
    IterationError => ("iteration.error", "iteration_error_payload", true, false),
    Notification => ("notification", "notification_payload", false, false),
    ProviderLimitsChanged => ("provider.limits_changed", "provider_limits_changed_payload", false, false),
    ProviderRetry => ("provider.retry", "provider_retry_payload", true, false),
    QueuePaused => ("queue.paused", "queue_paused_payload", false, false),
    QueueResumed => ("queue.resumed", "queue_resumed_payload", false, false),
    SessionAgentNameUpdated => ("session.agent_name_updated", "session_agent_name_updated_payload", false, false),
    SessionCreated => ("session.created", "session_created_payload", false, false),
    SessionDeleted => ("session.deleted", "session_deleted_payload", false, false),
    SessionGoalUpdated => ("session.goal_updated", "session_goal_updated_payload", false, false),
    SessionModelUpdated => ("session.model_updated", "session_model_updated_payload", false, false),
    SessionStatus => ("session.status", "session_status_payload", false, false),
    SessionTeamUpdated => ("session.team_updated", "team_update", false, false),
    SessionTitleUpdated => ("session.title_updated", "session_title_updated_payload", false, false),
    SettingsChanged => ("settings.changed", "settings_changed_payload", false, false),
    SpeechCommitted => ("speech.committed", "speech_committed_payload", false, false),
    SpeechInvalidated => ("speech.invalidated", "speech_invalidated_payload", false, false),
    SubscriptionReady => ("subscription.ready", "subscription_ready_payload", false, false),
    TaskEnded => ("task.ended", "task_event_payload", false, false),
    TaskStarted => ("task.started", "task_event_payload", false, false),
    TaskUpdated => ("task.updated", "task_event_payload", false, false),
    TurnAttachmentUpdated => ("turn.attachment_updated", "turn_attachment_updated_payload", false, false),
    TurnCancelled => ("turn.cancelled", "turn_terminal_payload", false, true),
    TurnCompleted => ("turn.completed", "turn_terminal_payload", false, true),
    TurnFailed => ("turn.failed", "turn_terminal_payload", false, true),
    TurnInput => ("turn.input", "turn_input_payload", true, false),
    TurnProgress => ("turn.progress", "turn_progress_payload", true, false),
    TurnQueued => ("turn.queued", "turn_queued_payload", false, false),
    TurnQueuedDeleted => ("turn.queued.deleted", "turn_queued_deleted_payload", false, false),
    TurnQueuedDrained => ("turn.queued.drained", "turn_queued_drained_payload", false, false),
    TurnQueuedMoved => ("turn.queued.moved", "turn_queued_moved_payload", false, false),
    TurnQueuedSent => ("turn.queued.sent", "turn_queued_sent_payload", false, false),
    TurnQueuedUpdated => ("turn.queued.updated", "turn_queued_updated_payload", false, false),
    TurnStarted => ("turn.started", "turn_started_payload", false, false),
    ViewClose => ("view.close", "view_close_payload", false, false),
    ViewOpen => ("view.open", "view_open_payload", false, false),
    ViewPatch => ("view.patch", "view_patch_payload", false, false),
    VoiceAdmission => ("voice.admission", "voice_admission_payload", false, false),
    VoiceInputOverflow => ("voice.input_overflow", "voice_input_overflow_payload", false, false),
    VoicePlayback => ("voice.playback", "voice_playback_payload", false, false),
    VoiceSpeech => ("voice.speech", "voice_speech_payload", false, false),
    VoiceUtterance => ("voice.utterance", "voice_utterance_payload", false, false),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum JobKind {
    Speech,
    Voice,
}

impl JobKind {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Speech => "speech.job",
            Self::Voice => "voice.job",
        }
    }

    pub fn frame(self, job: &Value) -> Result<Vec<u8>, vis_codec::sse::Error> {
        vis_codec::sse::encode_job_frame(self.name(), job)
    }
}

pub const TURN_END_PUSH: &str = "turn.end";

/// Canonical session event. Construct events with `Kind`; the journal reader also
/// accepts legacy names, including the `chunk.*` names of unknown turn phases.
#[derive(Clone, Debug, PartialEq)]
pub struct Event(Value);

impl Event {
    pub fn new(kind: Kind, sid: &str, seq: u64, ts: u64, fields: Fields) -> Self {
        Self::stamp(kind.name(), sid, seq, ts, fields)
    }

    /// Diagnostic event from the pinned turn stream, outside the typed payload set.
    pub fn response_parse(sid: &str, seq: u64, ts: u64, fields: Fields) -> Self {
        Self::stamp("chunk.response-parse", sid, seq, ts, fields)
    }

    fn stamp(name: &str, sid: &str, seq: u64, ts: u64, mut fields: Fields) -> Self {
        fields.insert("schema".into(), json!(1));
        fields.insert("seq".into(), json!(seq));
        fields.insert("ts".into(), json!(ts));
        fields.insert("session_id".into(), json!(sid));
        fields.insert("type".into(), json!(name));
        hash_map_order(&mut fields);
        Self(Value::Object(fields))
    }

    pub fn from_wire(value: Value) -> Option<Self> {
        if value["schema"].as_u64() == Some(1)
            && value["seq"].as_u64().is_some()
            && value["ts"].as_u64().is_some()
            && value["session_id"].as_str().is_some_and(|s| !s.is_empty())
            && value["type"].as_str().is_some_and(|s| !s.is_empty())
        {
            return Some(Self(value));
        }
        None
    }

    pub fn as_wire(&self) -> &Value {
        &self.0
    }

    pub fn into_wire(self) -> Value {
        self.0
    }

    // `stamp` and `from_wire` make sure that these three fields exist.
    pub fn seq(&self) -> u64 {
        self.0["seq"].as_u64().unwrap_or_default()
    }

    pub fn sid(&self) -> &str {
        self.0["session_id"].as_str().unwrap_or_default()
    }

    pub fn name(&self) -> &str {
        self.0["type"].as_str().unwrap_or_default()
    }

    pub fn kind(&self) -> Option<Kind> {
        Kind::from_name(self.name())
    }

    pub(crate) fn resequence(&mut self, seq: u64) {
        self.0["seq"] = json!(seq);
    }

    pub(crate) fn replay_elision(&self) -> Self {
        let mut marker: Fields = ["session_id", "turn_id", "view_id", "scope", "cursor"]
            .into_iter()
            .filter_map(|k| self.0.get(k).map(|v| (k.into(), v.clone())))
            .collect();
        marker.insert("schema".into(), json!(1));
        marker.insert("seq".into(), json!(self.seq()));
        marker.insert("ts".into(), self.0["ts"].clone());
        marker.insert("type".into(), json!(Kind::EventElided.name()));
        marker.insert("event_type".into(), json!(self.name()));
        marker.insert("reason".into(), json!("replay_unavailable"));
        hash_map_order(&mut marker);
        Self(Value::Object(marker))
    }

    pub fn gap(sid: &str, seq: u64, ts: u64, reset: bool) -> Self {
        let mut event = Self::stamp("replay", sid, seq, ts, Fields::new()).replay_elision();
        if reset {
            event.0["cursor"] = json!(seq);
        }
        event
    }
}

pub const AUDIT_AFTER_MS: u64 = 300_000;

/// Metadata from the session, team and Task owners. `tasks` pairs the Task
/// snapshot with its publication cursor. `None` omits both fields.
#[derive(Clone, Debug, Default)]
pub struct ReadyMetadata {
    pub goal: Value,
    pub agent_name: Option<String>,
    pub agents: Vec<Value>,
    pub team_clocks: Vec<Value>,
    pub tasks: Option<(u64, Vec<Value>)>,
}

#[derive(Debug)]
pub struct Ready<'a> {
    pub sid: &'a str,
    pub cursor: u64,
    pub turn_id: Option<&'a str>,
    pub live: bool,
    pub ts: u64,
    pub latest_iteration: Option<u64>,
    pub metadata: &'a ReadyMetadata,
}

impl Ready<'_> {
    pub fn into_wire(self) -> Value {
        let mut out = json!({
            "type": Kind::SubscriptionReady.name(), "session_id": self.sid,
            "cursor": self.cursor, "audit_after_ms": AUDIT_AFTER_MS,
            "current_turn_id": self.turn_id, "is_live": self.live,
            "server_time_ms": self.ts, "goal": self.metadata.goal,
        });
        if let Some(name) = &self.metadata.agent_name {
            out["agent_name"] = json!(name);
        }
        if let Some(n) = self.latest_iteration {
            out["latest_iteration"] = json!(n);
        }
        if !self.metadata.agents.is_empty() {
            out["agents"] = json!(self.metadata.agents);
        }
        if !self.metadata.team_clocks.is_empty() {
            out["team_clocks"] = json!(self.metadata.team_clocks);
        }
        if let Some((seq, tasks)) = &self.metadata.tasks {
            out["tasks_seq"] = json!(seq);
            out["tasks"] = json!(tasks);
        }
        if let Some(fields) = out.as_object_mut() {
            hash_map_order(fields);
        }
        out
    }
}

pub fn fleet_ready(ts: u64) -> Value {
    json!({"schema": 1, "type": Kind::SubscriptionReady.name(), "scope": "fleet", "seq": 0, "ts": ts})
}

// A stored string map becomes a hash trie after eight entries. Its sequence
// walks five-bit hash groups from the least significant group first. Equal
// hashes keep admission order. Journal lines and frames keep this wire order.
pub(crate) fn hash_map_order(fields: &mut Fields) {
    if fields.len() <= 8 {
        return;
    }
    let mut entries: Vec<_> = std::mem::take(fields).into_iter().collect();
    entries.sort_by_cached_key(|(name, _)| {
        let hash = name
            .encode_utf16()
            .fold(0u32, |h, c| h.wrapping_mul(31).wrapping_add(c.into()));
        let mut h = if hash == 0 {
            0
        } else {
            let k = hash
                .wrapping_mul(0xcc9e2d51)
                .rotate_left(15)
                .wrapping_mul(0x1b873593);
            let mut h = k.rotate_left(13).wrapping_mul(5).wrapping_add(0xe6546b64) ^ 4;
            h = (h ^ (h >> 16)).wrapping_mul(0x85ebca6b);
            h = (h ^ (h >> 13)).wrapping_mul(0xc2b2ae35);
            h ^ (h >> 16)
        };
        let mut order = 0u64;
        for _ in 0..7 {
            order = (order << 5) | u64::from(h & 31);
            h >>= 5;
        }
        order
    });
    fields.extend(entries);
}
