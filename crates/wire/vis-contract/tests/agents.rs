//! Each struct has exactly the fields of its schema, with the same rules for null.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use std::collections::BTreeSet;
use vis_contract::{
    agents::{AgentRun, TeamClock, TeamCounts},
    ids::AgentRef,
    nullable::Nullable,
    task::{Task, TaskOrigin},
    vocab::{
        AgentOutcome, AgentRole, AgentRunStatus, AgentStatus, RecordErrorCode, RecordStatus,
        TaskCancelReason, TaskKind, TaskState, TimelineKind,
    },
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
        AgentRunStatus,
        AgentRole,
        AgentOutcome,
        RecordStatus,
        RecordErrorCode,
        TimelineKind,
        TaskState,
        TaskKind,
        TaskCancelReason
    );
}
