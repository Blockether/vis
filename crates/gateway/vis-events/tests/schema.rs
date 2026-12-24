use serde_json::{Value, json};
use vis_events::{Event, JobKind, Kind, Payload, TURN_END_PUSH};
use vis_testkit::{assert_schema, load_fixture};

const SID: &str = "00000000-0000-0000-0000-000000000001";

fn sample(kind: Kind) -> Value {
    use Kind::*;
    match kind {
        BlockUpdated => {
            json!({"turn_id":"t", "step_id":"t:1", "base_revision":1, "revision":2,
                "block":{"id":"t:1:0", "index":0, "status":"running"}})
        }
        StepText => {
            json!({"turn_id":"t", "step_id":"t:1", "base_revision":1, "revision":2,
                "field":"thinking", "offset":0, "text":"next"})
        }
        StepUpdated => {
            json!({"turn_id":"t", "step":{"id":"t:1", "position":1, "revision":1,
                "status":"running", "blocks":[]}})
        }
        ContextUpdated => json!({"utilization":{}}),
        EventElided => json!({"event_type":"replay", "reason":"replay_unavailable"}),
        ExtensionsReloaded => json!({"reload_id":"r"}),
        TurnQueuedDeleted | TurnQueuedDrained | TurnStarted => json!({"turn_id":"t"}),
        Notification => json!({"text":"Ready", "level":"info", "scope":"session"}),
        ProviderLimitsChanged => json!({"provider_id":"p"}),
        QueuePaused => json!({"reason":"turn_failed", "held":1}),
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
        SessionAttached => {
            json!({"session_id":SID, "attach_id":1, "epoch":"e", "seq":3, "reset":true, "is_live":false, "server_time_ms":2, "turn":null})
        }
        SessionDetail => {
            json!({"session_id":SID, "attach_id":1, "goal":null, "tasks":[], "tasks_seq":0, "agents":[], "team_clocks":[]})
        }
        StreamReady => {
            json!({"stream_id":"s", "epoch":"e", "server_time_ms":2, "max_sessions":32})
        }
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
        TurnInterrupted => json!({"turn_id":"t", "status":"interrupted"}),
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
fn each_payload_keeps_its_json_and_matches_the_schema() {
    let schema: Value =
        serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
    let types = schema["$defs"]["session_event_type"]["oneOf"]
        .as_array()
        .unwrap();
    assert_eq!(types.len(), Kind::ALL.len());
    for documented in types {
        let name = documented["const"].as_str().unwrap();
        let kind = Kind::from_wire(name).unwrap();
        let body = sample(kind);
        let shape = documented["x-vis-payload"].as_str().unwrap();
        assert_schema("gateway.json", shape, &body);
        let payload = Payload::read(kind, &body).unwrap();
        assert_eq!((payload.kind(), json!(payload)), (kind, body));
        // These frames are sent by the attach writer, not stamped into the session log.
        if matches!(
            kind,
            Kind::StreamReady | Kind::SessionAttached | Kind::SessionDetail
        ) {
            continue;
        }
        let event = Event::new(SID, 7, 11, &payload);
        assert_eq!(
            (event.kind(), event.sid(), event.seq(), event.ts()),
            (Some(kind), SID, 7, 11)
        );
        assert_eq!(event.payload(), Some(payload));
        assert_schema("gateway.json", "session_event", event.as_wire());
        assert_eq!(Event::from_wire(event.as_wire().clone()), Some(event));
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
    let gap = gap.payload().unwrap();
    assert_schema("gateway.json", "event_elided_payload", &json!(gap));
}
