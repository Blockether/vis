//! The step builder against `contract/fixtures/transcript-steps.json`.

mod sent;

use sent::Sent;
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{
    activity::Projection,
    event::StepTextField,
    gateway::{Step, StepBlock, StepError, StepRevision, StepStatus, StepUserInput},
};
use vis_engine::step_view::{Change, StepViews, form_block};
use vis_engine::transcript::Form;
use vis_testkit::{assert_schema, load_fixture};

/// The fixture has no clock: drop the times that the builder gives a step.
fn untimed(mut step: Value) -> Value {
    let fields = step.as_object_mut().unwrap();
    fields.shift_remove("started_at");
    fields.shift_remove("duration_ms");
    step
}

fn untimed_steps(steps: &Value) -> Vec<Value> {
    steps
        .as_array()
        .unwrap()
        .iter()
        .cloned()
        .map(untimed)
        .collect()
}

fn payload(event: &Value) -> Value {
    let mut payload = event.clone();
    let fields = payload.as_object_mut().unwrap();
    for key in ["schema", "seq", "ts", "session_id", "type"] {
        fields.shift_remove(key);
    }
    if let Some(step) = fields.get_mut("step") {
        *step = untimed(step.take());
    }
    payload
}

fn read(steps: &Value) -> Vec<Step> {
    let steps = steps.as_array().unwrap().iter();
    steps.map(|step| Step::deserialize(step).unwrap()).collect()
}

fn revisions(steps: &[Step]) -> Vec<StepRevision> {
    steps.iter().map(StepRevision::from).collect()
}

/// Ask the builder for the change that `event` records.
fn drive(views: &mut StepViews, event: &Value) -> Option<Change> {
    if event["type"] == "step.text" {
        let field = StepTextField::from_wire(event["field"].as_str()?)?;
        return views.append(field, event["text"].as_str()?);
    }
    if event["type"] == "block.updated" {
        return views.block(StepBlock::deserialize(&event["block"]).unwrap(), true);
    }
    let step = Step::deserialize(&event["step"]).unwrap();
    let Some(held) = views.current() else {
        return Some(views.open(step.position, 0, step.user_input.unwrap_or_default()));
    };
    let has_text = held.thinking.is_some() || held.assistant_prose.is_some();
    views.edit(|open| open.user_input.clone_from(&step.user_input));
    if step.status == StepStatus::Running {
        return if has_text {
            views.clear()
        } else {
            views.send()
        };
    }
    // The calls that never ran have no start in the closed step.
    let never_ran =
        |block: &&StepBlock| block.status == StepStatus::Cancelled && block.started_at.is_none();
    views.wait(step.blocks.iter().filter(never_ran).cloned().collect());
    let ends = step
        .blocks
        .iter()
        .filter_map(|block| Some(block.started_at? + block.duration_ms.unwrap_or(0)));
    let end = ends.max().unwrap_or(0);
    views.edit(|open| {
        open.thinking = step.thinking;
        open.assistant_prose = step.assistant_prose;
        open.error = step.error;
    });
    views.close(step.status, end)
}

#[test]
fn the_builder_gives_every_event_and_state_of_the_fixture() {
    for case in load_fixture("transcript-steps")["cases"]
        .as_array()
        .unwrap()
    {
        let name = &case["name"];
        let log = case["log"].as_array().unwrap();
        let turn = log[0]["turn_id"].as_str().unwrap();
        let mut views = StepViews::new(turn.into(), &[]);
        // The steps as the journal has them.
        let mut stored: Vec<Step> = Vec::new();
        for (at, event) in log.iter().enumerate().skip(1) {
            let expected = &case["states"][at];
            if case["restart"] == at {
                // Start-up closes the stored steps. The resumed turn starts after them.
                stored = read(expected);
                views = StepViews::new(turn.into(), &stored);
            } else if event.get("steps").is_some() {
                assert_eq!(json!(views.revisions()), event["steps"], "{name} {at}");
            } else {
                let change =
                    drive(&mut views, event).unwrap_or_else(|| panic!("{name} {at}: no change"));
                let sent = Sent::from(&change.event);
                assert_eq!(sent.kind, event["type"], "{name} {at}");
                let def = format!("{}_payload", sent.kind.replace('.', "_"));
                assert_schema("gateway", &def, &sent.payload);
                assert_eq!(payload(&sent.payload), payload(event), "{name} {at}");
                assert_eq!(change.store.is_none(), event["type"] == "step.text");
                if let Some(record) = change.store {
                    stored.retain(|held| held.id != record.step.id);
                    stored.push(record.step);
                }
            }
            assert_eq!(views.revisions(), revisions(&read(expected)), "{name} {at}");
            let open = untimed_steps(expected)
                .pop()
                .filter(|step| step["status"] == "running");
            let held = views.current().map(|step| untimed(json!(step)));
            assert_eq!(held, open, "{name} {at}");
        }
        assert_eq!(
            untimed_steps(&json!(stored)),
            untimed_steps(&case["stored"]),
            "{name}"
        );
        assert!(!views.is_open());
    }
}

/// A run built after a restart from any stored point goes on from the stored revisions.
#[test]
fn a_restart_at_every_stored_step_goes_on_after_it() {
    for case in load_fixture("transcript-steps")["cases"]
        .as_array()
        .unwrap()
    {
        for state in case["states"].as_array().unwrap() {
            let mut prior = read(state);
            for step in &mut prior {
                if step.status == StepStatus::Running {
                    step.status = StepStatus::Interrupted;
                    step.revision += 1;
                }
            }
            let mut views = StepViews::new("turn".into(), &prior);
            let mut expected = revisions(&prior);
            assert_eq!(views.revisions(), expected);
            let next = views.position() + 1;
            let opened = Sent::from(&views.open(next, 1, Vec::new()).event).payload;
            assert_eq!(
                opened.get("previous"),
                expected.last().map(|step| json!(step)).as_ref()
            );
            expected.push(StepRevision {
                id: format!("turn:{next}").as_str().into(),
                position: next,
                revision: 1,
                status: StepStatus::Running,
            });
            assert_eq!(views.revisions(), expected);
        }
    }
}

/// Each change of a step carries its run, by the rule of `contract/fixtures/trace-runs.json`.
#[test]
fn live_changes_carry_the_run_of_their_step() {
    let mut views = StepViews::new("t1".into(), &[]);
    let head = |change: Option<Change>| {
        let payload = Sent::from(&change.unwrap().event).payload;
        let run = payload.get("run").unwrap_or(&payload["step"]["run"]);
        (
            run["head"].as_u64().unwrap(),
            run["kind"].as_str().unwrap().to_owned(),
        )
    };
    let steps = |head| (head, "steps".to_owned());
    let error = |head| (head, "error".to_owned());

    views.open(1, 0, Vec::new());
    assert_eq!(
        head(views.append(StepTextField::Thinking, "Look.")),
        steps(1)
    );
    assert_eq!(head(views.block(running("t1:1"), true)), steps(1));
    assert_eq!(head(views.close(StepStatus::Done, 1)), steps(1));
    views.open(2, 1, Vec::new());
    assert_eq!(head(views.block(running("t1:2"), true)), steps(1));
    views.close(StepStatus::Done, 2);
    let input = StepUserInput::new("q1".into(), "Stop after this.".into());
    assert_eq!(head(Some(views.open(3, 2, vec![input]))), steps(3));
    views.close(StepStatus::Done, 3);
    // The note that opens a run arrives after the step opened in the run before it.
    assert_eq!(head(Some(views.open(4, 3, Vec::new()))), steps(3));
    assert_eq!(head(views.append(StepTextField::Thinking, "Hm.")), steps(3));
    assert_eq!(
        head(views.append(StepTextField::AssistantProse, "Now the report.")),
        steps(4)
    );
    views.close(StepStatus::Done, 4);
    for position in [5, 6] {
        views.open(position, 4, Vec::new());
        views.edit(|open| open.error = Some(StepError::new("Provider timeout.")));
        assert_eq!(head(views.close(StepStatus::Failed, 5)), error(5));
    }
    views.open(7, 5, Vec::new());
    assert_eq!(head(views.close(StepStatus::Done, 6)), steps(7));
}

#[test]
fn activity_reaches_only_the_block_that_runs() {
    let mut views = StepViews::new("t".into(), &[]);
    let activity = Projection::deserialize(load_fixture("activity")).unwrap();
    views.open(1, 0, Vec::new());
    let mut block = running("t:1");
    block.started_at = Some(0);
    views.block(block.clone(), true);
    assert!(views.activity(2, 0, activity.clone()).is_none());
    assert!(views.activity(1, 1, activity.clone()).is_none());
    let change = views.activity(1, 0, activity.clone()).unwrap();
    let sent = Sent::from(&change.event);
    assert_eq!(sent.payload["block"]["activity"], json!(activity));
    assert!(change.store.is_none());
    block.status = StepStatus::Done;
    views.block(block, true);
    assert!(views.activity(1, 0, activity.clone()).is_none());
    views.close(StepStatus::Done, 1);
    assert!(views.activity(1, 0, activity).is_none());
}

// User report: a block that failed before it printed was missing, but the model got its error.
#[test]
fn only_a_finished_block_with_nothing_to_show_is_silent() {
    let silent = |result: Value| {
        let mut full =
            json!({"stdout":null,"error":null,"fatal":false,"attachments":[],"model_text":null});
        for (key, value) in result.as_object().unwrap() {
            full[key] = value.clone();
        }
        let form: Form = serde_json::from_value(json!({
            "call":{"id":"call","name":"py3","input":{"code":"run()"}},
            "code":"run()","finished_at":1,"result":full
        }))
        .unwrap();
        form_block("b".into(), 0, &form).silent
    };
    assert_eq!(silent(json!({})), Some(true));
    assert_eq!(silent(json!({"stdout":"text"})), Some(false));
    assert_eq!(silent(json!({"error":"PermissionError"})), Some(false));
    assert_eq!(silent(json!({"unfinished":"not_run"})), Some(false));
    assert_eq!(silent(json!({"unfinished":"interrupted"})), Some(false));
    assert_eq!(
        silent(json!({"activity":load_fixture("activity")})),
        Some(false)
    );
}

fn running(step: &str) -> StepBlock {
    StepBlock::new(format!("{step}:0").as_str().into(), 0, StepStatus::Running)
}
