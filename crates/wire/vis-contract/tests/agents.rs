//! Each struct has exactly the fields of its schema, with the same rules for null.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use std::collections::BTreeSet;
use vis_contract::{
    agents::{
        Agent, AgentCancelled, AgentMoment, AgentMomentKind, AgentOutcome, AgentRecord,
        AgentRecordStatus, AgentRole, AgentRun, AgentRunStatus, AgentStatus, AgentTimeline,
        SubagentTask, TeamChange, TeamClock, TeamCounts, TeamUpdate,
    },
    council::{
        CouncilBinding, CouncilEntry, CouncilEntryPage, CouncilMember, CouncilMemberState,
        CouncilOrigin, CouncilPublication, CouncilReadiness, CouncilReply, CouncilReplyState,
        CouncilSource, CouncilTask, CouncilThread, CouncilThreadPage, CouncilWatchTask,
    },
    ids::AgentRef,
    nullable::Nullable,
    task::{Task, TaskCancelReason, TaskKind, TaskOrigin, TaskState},
};

/// `file` and the pointer of one object schema.
struct Shape(&'static str, &'static str);

impl Shape {
    fn schema(&self) -> Value {
        let path = vis_testkit::current_workspace()
            .unwrap()
            .join("contract/schema")
            .join(self.0);
        let file: Value = serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap();
        file.pointer(self.1).unwrap().clone()
    }

    fn accepts(&self, value: &Value) -> bool {
        match self.1.strip_prefix("/$defs/") {
            Some(name) => vis_testkit::validate_schema(self.0, name, value).is_ok(),
            None => vis_testkit::validate_root_schema(self.0, value).is_ok(),
        }
    }
}

fn keys(value: &Value) -> BTreeSet<String> {
    value.as_object().unwrap().keys().cloned().collect()
}

/// `full` has every field, `minimal` only the required ones.
fn check<T: Serialize + DeserializeOwned>(shape: &Shape, full: &T, minimal: &T) {
    let (schema, full, minimal) = (shape.schema(), json!(full), json!(minimal));
    assert_eq!(keys(&full), keys(&schema["properties"]), "properties");
    let required = schema.get("required").cloned().unwrap_or(json!([]));
    let required: BTreeSet<String> = serde_json::from_value(required).unwrap();
    assert_eq!(keys(&minimal), required, "required");

    let again = |value: &Value| serde_json::from_value::<T>(value.clone()).map(|row| json!(row));
    for value in [&full, &minimal] {
        assert!(shape.accepts(value), "{value}");
        assert_eq!(again(value).unwrap(), *value);
    }
    for key in keys(&full) {
        let mut absent = full.clone();
        absent.as_object_mut().unwrap().remove(&key);
        let mut null = full.clone();
        null[&key] = Value::Null;
        for value in [absent, null] {
            if shape.accepts(&value) {
                assert_eq!(again(&value).unwrap(), value, "{key}");
            } else if let Ok(written) = again(&value) {
                assert!(shape.accepts(&written), "{key}: {written}");
            }
        }
    }
}

/// `check` with both rows as they are on the wire.
fn check_wire<T: Serialize + DeserializeOwned>(shape: &Shape, full: &Value, minimal: &Value) {
    let read = |value: &Value| {
        let row = serde_json::from_value::<T>(value.clone()).unwrap();
        assert_eq!(json!(row), *value);
        row
    };
    check(shape, &read(full), &read(minimal));
}

#[test]
fn a_task_has_the_fields_of_the_contract() {
    let origin = TaskOrigin {
        turn: Nullable::Value(5),
        iteration: Nullable::Value(3),
        extension: Some("voice".into()),
        block: Some("b1".into()),
    };
    check(
        &Shape("task.json", "/$defs/origin"),
        &origin,
        &TaskOrigin::default(),
    );
    let minimal = Task {
        id: "p19".into(),
        session_id: "s1".into(),
        kind: TaskKind::Shell,
        name: "shell()".into(),
        label: None,
        state: TaskState::Running,
        origin: TaskOrigin::default(),
        started_at: 10,
        ended_at: None,
        cancel_reason: None,
        error: None,
        view_ids: vec![],
        detached: false,
    };
    let full = Task {
        id: "p19".into(),
        session_id: "s1".into(),
        kind: TaskKind::Shell,
        name: "shell()".into(),
        label: Some("cargo test".into()),
        state: TaskState::Cancelled,
        origin,
        started_at: 10,
        ended_at: Some(20),
        cancel_reason: Some(TaskCancelReason::Person),
        error: Some("Stopped.".into()),
        view_ids: vec!["v1".into()],
        detached: true,
    };
    check(&Shape("task.json", ""), &full, &minimal);
}

#[test]
fn team_rows_have_the_fields_of_the_contract() {
    let minimal = TeamClock {
        turn_id: "t".into(),
        worked_ms: 5,
        busy_started_at: None,
        elapsed_ms: None,
    };
    let full = TeamClock {
        turn_id: "t".into(),
        worked_ms: 5,
        busy_started_at: Some(10),
        elapsed_ms: Some(7),
    };
    check(&Shape("agents.json", "/$defs/team_clock"), &full, &minimal);
    let counts = TeamCounts {
        active: 1,
        total: 3,
    };
    check(
        &Shape("gateway.json", "/$defs/session_team"),
        &counts,
        &counts,
    );
}

#[test]
fn an_agent_has_the_fields_of_the_contract() {
    let minimal = json!({"session_id":"c", "parent_id":"p", "leader_id":"p", "team_id":"t",
        "task":"Check", "title":"Checks", "status":"queued", "iterations_used":0});
    let full = json!({"id":"a1", "session_id":"c", "parent_id":"p", "leader_id":"p",
        "team_id":"t", "task":"Check", "title":"Checks", "role":"verify", "status":"completed",
        "after":["a2"], "iterations_used":3, "provider":"test", "model":"first",
        "pending_input":true, "pending_input_count":1, "question":"Which?",
        "question_entry_id":7, "activity":"Reads", "note":"Half done.", "result":"Done.",
        "outcome":"passed", "created_at":1, "resumed_at":2, "started_at":3, "finished_at":9,
        "inherited_turns":0, "resumed_turns":1, "turn_ids":["t"], "worked_ms":6,
        "busy_started_at":3, "elapsed_ms":6, "runs":[{"start":3, "end":9, "status":"completed"}]});
    check_wire::<Agent>(&Shape("agents.json", "/$defs/agent"), &full, &minimal);
    let team = json!({"active":0, "total":1});
    let update = json!({"team":team, "child_id":"c", "agents":[full],
        "changes":[{"session_id":"c", "note":"Half done."}],
        "team_clocks":[{"turn_id":"t", "worked_ms":6}], "removed":["d"]});
    check_wire::<TeamUpdate>(
        &Shape("gateway.json", "/$defs/team_update"),
        &update,
        &json!({"team":team, "agents":[]}),
    );
    check_wire::<TeamChange>(
        &Shape("gateway.json", "/$defs/team_change"),
        &json!({"session_id":"c", "activity":"Reads", "note":null}),
        &json!({"session_id":"c"}),
    );
}

#[test]
fn the_replies_about_an_agent_have_the_fields_of_the_contract() {
    let task = json!({"id":"a1", "session_id":"c"});
    let shape = Shape("agents.json", "/$defs/subagent_task");
    check_wire::<SubagentTask>(&shape, &task, &task);
    let cancelled = json!({"session_id":"c", "status":"cancelled", "cancelled":["c"]});
    let shape = Shape("agents.json", "/$defs/cancelled");
    check_wire::<AgentCancelled>(&shape, &cancelled, &cancelled);
    let moment = json!({"at":1, "kind":"note", "text":"Half done."});
    let timeline = json!({"session_id":"c", "items":[moment]});
    let shape = Shape("agents.json", "/$defs/timeline");
    check_wire::<AgentTimeline>(&shape, &timeline, &timeline);
    let end = json!({"at":2, "kind":"finished", "status":"completed", "outcome":"passed"});
    let read: AgentMoment = serde_json::from_value(end.clone()).unwrap();
    assert_eq!(json!(read), end);

    let full = json!({"session_id":"c", "id":"a1", "status":"completed", "after":["a2"],
        "result":"Done.", "outcome":"passed", "answer":"All good.", "question":"Which?",
        "question_entry_id":7, "iterations_used":3, "notes":["Half done."],
        "messages":[{"entry_id":8, "content":"Look"}], "step_ms":4, "elapsed_ms":6,
        "alerts":[], "warning":"Slow.", "error":{"code":"provider_failed", "message":"Stopped."}});
    let record: AgentRecord = serde_json::from_value(full.clone()).unwrap();
    assert_eq!(json!(record), full);
    assert!(Shape("agents.json", "/$defs/record").accepts(&full));
}

#[test]
fn a_council_entry_has_the_fields_of_the_contract() {
    let origin = json!({"session_id":"s", "scope":{"turn":1, "iter":2, "next_form":1},
        "operation_id":"o", "session_state_id":"x", "session_turn_soul_id":"y",
        "session_turn_state_id":"z", "session_turn_iteration_id":"i", "tool_call_id":"call"});
    let bare = json!({"session_id":"s", "scope":null});
    let source_ref = Shape("council.json", "/$defs/source_ref");
    check_wire::<CouncilOrigin>(&source_ref, &origin, &bare);
    let reply = json!({"session_id":"r", "state":"replied", "reply_entry_id":9,
        "delivered_turn_id":"t", "delivered_at":4});
    let shape = Shape("council.json", "/$defs/reply_state");
    let pending = json!({"session_id":"r", "state":"pending"});
    check_wire::<CouncilReply>(&shape, &reply, &pending);
    let minimal = json!({"thread_id":7, "space_id":null, "content":"Look", "author_session_id":"s",
        "created_at":1, "source":"sdk", "ping":[], "entry_id":7});
    let full = json!({"thread_id":7, "space_id":"g", "content":"Look", "author_session_id":"s",
        "created_at":1, "source":"host", "ping":["r"], "title":"Parser", "source_ref":origin,
        "reply_required":true, "reply_to":7, "replies":[reply], "entry_id":8,
        "tasks":[{"id":"a1", "session_id":"r"}]});
    check_wire::<CouncilEntry>(&Shape("council.json", "/$defs/entry"), &full, &minimal);
    let publication = json!({"thread_id":7, "space_id":"g", "source_ref":origin, "entry_id":8});
    let shape = Shape("council.json", "/$defs/publication_ref");
    let plain = json!({"thread_id":7, "space_id":"g", "entry_id":8});
    check_wire::<CouncilPublication>(&shape, &publication, &plain);
    let page = json!({"entries":[minimal], "after":7, "has_more":false});
    let shape = Shape("council.json", "/$defs/entry_page");
    check_wire::<CouncilEntryPage>(&shape, &page, &page);
    let thread = json!({"thread_id":7, "title":"Parser", "author_session_id":"s", "created_at":1});
    let shape = Shape("council.json", "/$defs/thread");
    check_wire::<CouncilThread>(&shape, &thread, &thread);
    let page = json!({"entries":[thread], "after":7, "has_more":false});
    let shape = Shape("council.json", "/$defs/thread_page");
    check_wire::<CouncilThreadPage>(&shape, &page, &page);
}

/// The task of a publish result has the session of the child or a token, never both.
#[test]
fn a_council_task_has_a_session_or_a_token() {
    let task: SubagentTask = serde_json::from_value(json!({"id":"a1", "session_id":"c"})).unwrap();
    let task = CouncilTask::from(task);
    let handle = CouncilTask {
        token: Some("secret".into()),
        ..CouncilTask::new(task.id)
    };
    let shape = Shape("council.json", "/$defs/entry_task");
    for (task, wire) in [
        (&task, json!({"id":"a1", "session_id":"c"})),
        (&handle, json!({"id":"a1", "token":"secret"})),
    ] {
        assert_eq!(json!(task), wire);
        assert!(shape.accepts(&wire));
    }
}

#[test]
fn a_council_watch_has_the_fields_of_the_contract() {
    let ready = json!({"cursor":"cursor:s:3",
        "pings":[{"entry_id":7, "author_session_id":"s", "created_at":1}],
        "requests":[{"session_id":"c", "entry_id":8}]});
    let shape = Shape("gateway.json", "/$defs/council_readiness");
    check_wire::<CouncilReadiness>(&shape, &ready, &ready);
    let watch = json!({"id":"w1", "kind":"tool", "name":"w1 council.changed()"});
    let mut done = watch.clone();
    done["value"] = ready;
    let shape = Shape("gateway.json", "/$defs/council_watch_task");
    check_wire::<CouncilWatchTask>(&shape, &done, &watch);
    let member = json!({"session_id":"s", "title":"Lead", "state":"running"});
    let shape = Shape("council.json", "/$defs/member");
    check_wire::<CouncilMember>(&shape, &member, &member);
    let binding = json!({"space_ids":["g"], "activation_id":"t"});
    let shape = Shape("council.json", "/$defs/binding");
    check_wire::<CouncilBinding>(
        &shape,
        &binding,
        &json!({"space_ids":[], "activation_id":null}),
    );
}

#[test]
fn a_run_has_the_fields_of_the_contract() {
    let minimal = AgentRun {
        start: 1,
        end: 2,
        status: AgentRunStatus::Failed,
        outcome: None,
    };
    let full = AgentRun {
        outcome: Some(AgentOutcome::Failed),
        ..minimal.clone()
    };
    let run = "/$defs/agent/properties/runs/items";
    let schema = Shape("agents.json", run).schema();
    assert_eq!(keys(&json!(full)), keys(&schema["properties"]));
    let required: BTreeSet<String> = serde_json::from_value(schema["required"].clone()).unwrap();
    assert_eq!(keys(&json!(minimal)), required);
    // A stored run can have an outcome of null. It is written without the key.
    let stored = json!({"start":1, "end":2, "status":"failed", "outcome":null});
    assert_eq!(serde_json::from_value::<AgentRun>(stored).unwrap(), minimal);
}

#[test]
fn a_status_is_active_or_has_an_end_or_waits() {
    let of = |keep: fn(AgentStatus) -> bool| {
        let all = AgentStatus::ALL.iter().copied();
        all.filter(|status| keep(*status)).collect::<Vec<_>>()
    };
    assert_eq!(
        of(AgentStatus::is_active),
        [AgentStatus::Queued, AgentStatus::Running]
    );
    assert_eq!(
        of(|status| AgentRunStatus::of(status).is_none() && !status.is_active()),
        [AgentStatus::Waiting, AgentStatus::Blocked]
    );
    assert_eq!(
        of(AgentStatus::is_terminal),
        [
            AgentStatus::Completed,
            AgentStatus::Failed,
            AgentStatus::Cancelled,
            AgentStatus::Blocked
        ]
    );
    for end in AgentRunStatus::ALL {
        let status = AgentStatus::from_wire(end.wire()).unwrap();
        assert_eq!(AgentRunStatus::of(status), Some(*end));
    }
}

#[test]
fn a_child_reference_is_text_on_the_wire() {
    let child: AgentRef = serde_json::from_value(json!("a2")).unwrap();
    assert_eq!(json!(child), json!("a2"));
    for other in [json!("a0"), json!("t2"), json!(2), json!(null)] {
        assert!(serde_json::from_value::<AgentRef>(other).is_err());
    }
}

#[test]
fn each_word_reads_and_writes_as_itself() {
    macro_rules! words {
        ($($name:ident),*) => {$(
            for word in $name::ALL {
                assert_eq!($name::from_wire(word.wire()), Some(*word));
                assert_eq!(json!(word), json!(word.wire()));
                assert_eq!(serde_json::from_value::<$name>(json!(word.wire())).unwrap(), *word);
            }
            assert!($name::from_wire("").is_none());
            assert!(serde_json::from_value::<$name>(json!("no such word")).is_err());
        )*};
    }
    words!(
        AgentStatus,
        AgentRecordStatus,
        AgentRunStatus,
        AgentMomentKind,
        AgentRole,
        AgentOutcome,
        CouncilMemberState,
        CouncilReplyState,
        CouncilSource,
        TaskState,
        TaskKind,
        TaskCancelReason
    );
}
