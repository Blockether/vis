use serde_json::{Value, json};
use vis_events::{Event, Fields, JobKind, Kind, TURN_END_PUSH};
use vis_testkit::{assert_schema, load_fixture};

const SID: &str = "00000000-0000-0000-0000-000000000001";

fn sample(kind: Kind) -> Value {
    use Kind::*;
    match kind {
        BlockActivity => {
            json!({"turn_id":"t", "form_index":0, "activity":{"state":"running", "counts":{"running":0,"succeeded":0,"failed":0,"cancelled":0},"rows":[]}})
        }
        BlockOutput | BlockPreview | BlockStarted => json!({"turn_id":"t", "form_index":0}),
        ContentBlockCompleted => json!({"turn_id":"t", "block_id":"b"}),
        ContentBlockDelta => {
            json!({"turn_id":"t", "block_id":"b", "field":"text", "text":"next", "offset":0})
        }
        ContentBlockStarted => {
            json!({"turn_id":"t", "block":{"id":"b", "type":"prose", "markdown":"next"}})
        }
        ContextUpdated => json!({"utilization":{}}),
        EventElided => json!({"event_type":"replay", "reason":"replay_unavailable"}),
        ExtensionsReloaded => json!({"reload_id":"r"}),
        IterationCompleted | IterationError | ProviderRetry | TurnQueuedDeleted
        | TurnQueuedDrained | TurnStarted => json!({"turn_id":"t"}),
        Notification => json!({"text":"Ready", "level":"info", "scope":"session"}),
        ProviderLimitsChanged => json!({"provider_id":"p"}),
        QueuePaused => json!({"reason":"wait", "held":1}),
        QueueResumed => json!({"is_auto":false}),
        SecretsStored => {
            json!({"origin":"tool", "secrets":[{"name":"GH", "kind":"github-pat", "source":"detected", "scope":"session", "hosts":null, "created_at":1}]})
        }
        SessionAgentNameUpdated => json!({"agent_name":"Vis"}),
        SessionCreated | SessionDeleted => json!({}),
        SessionGoalUpdated => json!({"goal":null}),
        SessionModelUpdated => json!({"provider":"p", "model":"m"}),
        SessionStatus => {
            json!({"is_live":false, "is_awaiting_input":false, "awaiting_input_count":0, "current_turn_id":null})
        }
        SessionPromptSuggested => json!({"turn_id":"t", "text":"Run the tests"}),
        SessionTeamUpdated => load_fixture("team-updated")["events"][0].clone(),
        SessionTitleUpdated => json!({"title":"Name"}),
        SettingsChanged => json!({"target":{"scope":"global"}}),
        SpeechCommitted => {
            json!({"turn_id":"t", "iteration":1, "segment_index":0, "source":"prose", "block_id":"b", "text":"Hi", "source_start":0, "source_end":2})
        }
        SpeechInvalidated => json!({"turn_id":"t", "reason":"cancelled"}),
        SubscriptionReady => {
            json!({"cursor":0, "current_turn_id":null, "is_live":false, "server_time_ms":2, "goal":null})
        }
        TaskEnded | TaskStarted | TaskUpdated => json!({"task":load_fixture("task")}),
        TurnAttachmentUpdated => json!({"turn_id":"t", "attachment_id":"a", "change":"measures"}),
        TurnCancelled => json!({"turn_id":"t", "status":"cancelled"}),
        TurnCompleted => json!({"turn_id":"t", "status":"completed"}),
        TurnFailed => json!({"turn_id":"t", "status":"failed"}),
        TurnInput => json!({"turn_id":"t", "messages":[]}),
        TurnProgress => json!({"turn_id":"t", "progress":"waiting"}),
        TurnQueued | TurnQueuedUpdated => {
            json!({"turn_id":"t", "request":"Read this", "deliver":"turn_end"})
        }
        TurnQueuedMoved => json!({"turn_id":"t", "queue":[]}),
        TurnQueuedSent => json!({"turn_id":"t", "into_turn_id":"u"}),
        ViewClose => {
            json!({"kind":"live", "view_id":"live-one", "result":load_fixture("view")["result"]})
        }
        ViewOpen => {
            json!({"kind":"live", "view_id":"live-one", "view":load_fixture("view")["live"]})
        }
        ViewPatch => {
            json!({"kind":"live", "view_id":"live-one", "first_seq":1, "patch":load_fixture("view")["patch"]})
        }
        VoiceAdmission | VoiceUtterance => {
            json!({"voice_session_id":SID, "utterance_id":1, "idempotency_key":"u1", "text":"Hi", "revision":0})
        }
        VoiceInputOverflow => {
            json!({"voice_session_id":SID, "capture_generation":1, "operation":"audio", "active_operation":null, "active_duration_ms":1, "queue_depth":1, "buffered_ms":20, "audio_frames":1})
        }
        VoicePlayback => {
            json!({"voice_session_id":SID, "segment_id":1, "turn_id":"t", "output_epoch":1, "generated":1, "played":1, "reason":"completed"})
        }
        SessionVc => {
            json!({"kind":"git", "repo":"vis", "branch":"main", "modified":0, "computed_at":1, "stale":false, "computing":false})
        }
        VoiceSpeech => {
            json!({"id":1, "epoch":1, "turn_id":"t", "source":"prose", "generated":1, "sent":1, "played":1, "finished":false})
        }
    }
}

#[test]
fn a_held_queued_row_names_the_end_of_its_hold_only() {
    // The token that owns a hold never reaches another client.
    vis_testkit::assert_schema(
        "gateway.json",
        "turn_queued_updated_payload",
        &json!({"turn_id":"t", "request":"Read this", "deliver":"turn_end",
            "display_request":"Read", "attachment_previews":[],
            "edit":{"expires_at":60}}),
    );
    vis_testkit::assert_schema(
        "gateway.json",
        "queued_turn_edit_hold",
        &json!({"expires_at":60}),
    );
    vis_testkit::assert_schema(
        "gateway.json",
        "turn_queue_edit",
        &json!({"edit_action":"hold", "edit_token":"k"}),
    );
}

#[test]
fn each_declared_kind_has_a_valid_wire_constructor() {
    let schema: Value =
        serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
    let types = schema["$defs"]["session_event_type"]["oneOf"]
        .as_array()
        .unwrap();
    // These frames are sent by the attach writer, not stamped into the session log.
    let attach = [
        ("stream.ready", "stream_ready_payload"),
        ("session.attached", "session_attached_payload"),
        ("session.detail", "session_detail_payload"),
    ];
    assert_eq!(types.len(), Kind::ALL.len() + attach.len());
    for documented in types {
        let name = documented["const"].as_str().unwrap();
        if let Some((_, payload)) = attach.iter().find(|(frame, _)| *frame == name) {
            assert_eq!(documented["x-vis-payload"], *payload);
            continue;
        }
        let kind = Kind::from_name(name).unwrap();
        assert_eq!(documented["x-vis-payload"], kind.payload_schema());
        assert_eq!(
            documented["x-vis-turn-stream"] == true,
            kind.is_turn_stream()
        );
        assert_eq!(
            documented["x-vis-turn-terminal"] == true,
            kind.is_terminal()
        );
        let mut fields = sample(kind).as_object().unwrap().clone();
        assert_schema(
            "gateway.json",
            kind.payload_schema(),
            &Value::Object(fields.clone()),
        );
        for field in ["schema", "seq", "ts", "session_id", "type"] {
            fields.insert(field.into(), json!("spoof"));
        }
        let event = Event::new(kind, SID, 7, 11, fields);
        assert_eq!(
            (event.kind(), event.sid(), event.seq()),
            (Some(kind), SID, 7)
        );
        assert_eq!(event.as_wire()["ts"], 11);
        assert_schema("gateway.json", "session_event", event.as_wire());
    }
    let elision = json!({"id":"job-1", "is_elided":true});
    assert_schema("gateway.json", "job_event_payload", &elision);
    for kind in [JobKind::Voice, JobKind::Speech] {
        assert_schema("gateway.json", "job_event_type", &json!(kind.name()));
        assert!(
            kind.frame(&elision)
                .unwrap()
                .starts_with(format!("event: {}\n", kind.name()).as_bytes())
        );
    }
    assert_schema("gateway.json", "push_event_type", &json!(TURN_END_PUSH));
}

#[test]
fn a_gap_has_no_rewind_cursor_and_matches_the_event_schema() {
    let gap = Event::gap(SID, 1, 2);
    assert!(gap.as_wire().get("cursor").is_none());
    assert_schema("gateway.json", "session_event", gap.as_wire());
    let mut fields: Fields = gap.as_wire().as_object().unwrap().clone();
    for key in ["schema", "seq", "ts", "session_id", "type"] {
        fields.shift_remove(key);
    }
    assert_schema(
        "gateway.json",
        "event_elided_payload",
        &Value::Object(fields),
    );
}
