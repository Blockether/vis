//! Publish one Activity projection for the calls in an active session form.

use crate::store::guest_files::Active;
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    rc::{Rc, Weak},
};
use vis_engine::driver::Run;
use vis_events::Kind;
use vis_gateway_core::{ApiError, Gateway};
use vis_guest::CallId;

pub(in super::super) struct Activity {
    gateway: Weak<Gateway>,
    active: Active,
    sid: String,
    projection: RefCell<Option<Projection>>,
}

type Form = (Run, u64, usize);
const MAX_ROWS: usize = 64;
const MAX_PRESENTATION: usize = 256 * 1024;

struct Projection {
    form: Form,
    rows: Vec<Row>,
    bytes: usize,
}

#[derive(Clone, Copy, PartialEq)]
pub(in super::super) enum State {
    Running,
    Succeeded,
    Failed,
    Cancelled,
}

const STATES: [&str; 4] = ["running", "succeeded", "failed", "cancelled"];

struct Row {
    call: CallId,
    operation: String,
    presenter: String,
    state: State,
    presentation: Option<Value>,
    bytes: usize,
}

pub(in super::super) struct Scope<'a>(&'a Activity, &'a CallId);

impl Scope<'_> {
    pub(in super::super) async fn finish(&self, state: State, result: Option<&Value>) {
        let card = result.and_then(|value| {
            let slot = self.0.projection.borrow();
            slot.as_ref()?
                .rows
                .iter()
                .find(|row| row.call == *self.1)?
                .result_card(value)
        });
        let _ = self.0.emit(self.1, state, card).await;
    }
}

impl Row {
    // Decode by reference. Grouped findings expand back into one message per site.
    fn result_card(&self, value: &Value) -> Option<(Value, usize)> {
        use serde::Deserialize;
        use vis_tools::language::presentation as view;
        if self.presentation.is_some()
            || !matches!(self.presenter.as_str(), "tests" | "format" | "lint")
        {
            return None;
        }
        let value = value.get("__vis_attrs__").unwrap_or(value);
        let mut budget = MAX_PRESENTATION;
        for row in ["failures", "diagnostics"]
            .into_iter()
            .filter_map(|key| value.get(key)?.as_array())
            .flatten()
        {
            let copies = row
                .get("also")
                .and_then(Value::as_array)
                .map_or(0, Vec::len);
            let bytes = ["message", "rule"]
                .into_iter()
                .filter_map(|k| row.get(k)?.as_str())
                .map(str::len)
                .sum::<usize>();
            budget = budget.checked_sub(copies.checked_mul(bytes)?)?;
        }
        let label = &self.operation;
        let card = match self.presenter.as_str() {
            "tests" => view::test_presentation(label, &Deserialize::deserialize(value).ok()?),
            "format" => view::format_presentation(label, &Deserialize::deserialize(value).ok()?),
            "lint" if value.get("errors").is_some() => {
                view::lint_presentation(label, &Deserialize::deserialize(value).ok()?)
            }
            "lint" => view::syntax_presentation(label, &Deserialize::deserialize(value).ok()?),
            _ => return None,
        };
        let bytes = vis_codec::wire::canonical_json_str(&card).len();
        (bytes <= MAX_PRESENTATION && vis_guest::runtime::services::activity_presentation(&card))
            .then_some((card, bytes))
    }
}

impl Activity {
    pub(in super::super) fn new(gateway: Weak<Gateway>, active: Active, sid: String) -> Rc<Self> {
        Rc::new(Self {
            gateway,
            active,
            sid,
            projection: RefCell::default(),
        })
    }

    pub(in super::super) fn begin<'a>(
        &'a self,
        call: &'a CallId,
        operation: &str,
        declaration: &Value,
    ) -> Option<Scope<'a>> {
        let form = self.active.form(&self.sid)?;
        let presenter = declaration["activity"]["presenter"]
            .as_str()
            .filter(|name| {
                [
                    "generic",
                    "shell",
                    "tests",
                    "patch",
                    "observation",
                    "lint",
                    "repl",
                    "format",
                    "list",
                ]
                .contains(name)
            })
            .unwrap_or("generic");
        let mut projection = self.projection.borrow_mut();
        if projection.as_ref().is_some_and(|old| old.form != form) {
            *projection = None;
        }
        let p = projection.get_or_insert_with(|| Projection {
            form,
            rows: Vec::new(),
            bytes: 0,
        });
        if p.rows.len() == MAX_ROWS {
            return None;
        }
        p.rows.push(Row {
            call: call.clone(),
            operation: operation.into(),
            presenter: presenter.into(),
            state: State::Running,
            presentation: None,
            bytes: 0,
        });
        Some(Scope(self, call))
    }

    pub(super) async fn publish(&self, call: &CallId, payload: Value) -> Result<Value, ApiError> {
        if vis_guest::runtime::services::activity_presentation(&payload) {
            let bytes = vis_codec::wire::canonical_json_str(&payload).len();
            return self
                .emit(call, State::Running, Some((payload, bytes)))
                .await
                .map(Value::Bool);
        }
        Ok(json!(self.projection.borrow().as_ref().is_some_and(|p| {
            p.rows
                .iter()
                .any(|row| row.call == *call && row.state == State::Running)
        })))
    }

    async fn emit(
        &self,
        call: &CallId,
        state: State,
        new: Option<(Value, usize)>,
    ) -> Result<bool, ApiError> {
        let fields = {
            let mut slot = self.projection.borrow_mut();
            let Some(p) = slot
                .as_mut()
                .filter(|p| self.active.form(&self.sid).as_ref() == Some(&p.form))
            else {
                return Ok(false);
            };
            let Some(row) = p
                .rows
                .iter_mut()
                .find(|row| row.call == *call && row.state == State::Running)
            else {
                return Ok(false);
            };
            row.state = state;
            let changed = new.is_some() || row.presentation.is_some();
            if let Some((new, bytes)) = new {
                let size = p.bytes - row.bytes + bytes;
                if bytes > MAX_PRESENTATION || size > 2 * MAX_PRESENTATION {
                    return Ok(true);
                }
                row.presentation = Some(new);
                row.bytes = bytes;
                p.bytes = size;
            }
            if !changed {
                return Ok(true);
            }
            let Some(activity) = p.wire() else {
                return Ok(true);
            };
            let (run, iteration, index) = &p.form;
            vis_events::Fields::from_iter([
                ("turn_id".into(), json!(run.turn_id)),
                ("iteration".into(), json!(iteration)),
                ("form_index".into(), json!(index)),
                ("activity".into(), activity),
            ])
        };
        if let Some(gw) = self.gateway.upgrade() {
            gw.services()
                .events
                .publish_view(
                    Some(&self.sid),
                    Kind::BlockActivity,
                    gw.ports().clock.wall_ms(),
                    fields,
                    true,
                )
                .await?;
        }
        Ok(true)
    }

    pub(in super::super) fn clear(&self) {
        self.projection.borrow_mut().take();
    }

    /// The driver reads the last projection after it revokes the form, before turn end.
    pub(in super::super) fn cancel(
        &self,
        run: &Run,
        iteration: u64,
        index: usize,
    ) -> Option<Value> {
        let mut slot = self.projection.borrow_mut();
        let (old, step, form) = &slot.as_ref()?.form;
        if old != run || *step != iteration || *form != index {
            return None;
        }
        let mut p = slot.take()?;
        for row in &mut p.rows {
            if row.state == State::Running {
                row.state = State::Cancelled;
            }
        }
        p.wire()
    }
}

impl Projection {
    fn wire(&self) -> Option<Value> {
        let mut counts = [0; 4];
        let rows: Vec<_> = self.rows.iter().enumerate().filter_map(|(idx, row)| {
            let presentation = row.presentation.as_ref()?;
            let state = row.state as usize;
            if let Some(count) = counts.get_mut(state) {
                *count += 1;
            }
            Some(json!({"id":row.call.0,"sequence":idx+1,"operation":row.operation,"presenter":row.presenter,
                "signal":"generic","state":STATES.get(state),"summary":"","resources":[],"evidence":[],
                "presentation":presentation}))
        }).collect();
        if rows.is_empty() {
            return None;
        }
        let state = [
            State::Running,
            State::Failed,
            State::Cancelled,
            State::Succeeded,
        ]
        .into_iter()
        .find(|s| counts.get(*s as usize).is_some_and(|n| *n != 0))?;
        let counts: serde_json::Map<String, Value> = STATES
            .iter()
            .zip(counts)
            .map(|(key, n)| ((*key).into(), json!(n)))
            .collect();
        Some(json!({"state": STATES.get(state as usize), "counts":counts, "rows":rows}))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn language_activity_uses_the_result_unless_the_worker_published_its_own() {
        let mut row = Row {
            call: CallId("tests".into()),
            operation: "run_tests".into(),
            presenter: "tests".into(),
            state: State::Running,
            presentation: None,
            bytes: 0,
        };
        let result = json!({"language":"go","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true});
        let (card, _) = row.result_card(&result).unwrap();
        assert_eq!(card["summary"], "3 passed");
        let record = json!({"__vis_object__":"TestResult", "__vis_attrs__":result, "__vis_text__":"3 passed"});
        assert_eq!(row.result_card(&record).unwrap().0, card);
        assert_eq!(card["verdict"], "passed");
        assert!(row.result_card(&json!({"language":"go"})).is_none());
        row.presentation = Some(card);
        assert!(row.result_card(&result).is_none());
        row.presentation = None;
        row.presenter = "lint".into();
        let lint = json!({"language":"go","files":2,"errors":2,"warnings":0,"is_clean":false,"diagnostics":[{"level":"error","message":"unused","path":"a.go","line":1,"column":1,"count":2,"also":[{"path":"b.go","line":2,"column":1,"position":1}]}]});
        let (card, _) = row.result_card(&lint).unwrap();
        assert_eq!(card["verdict"], "failed");
        assert!(card.to_string().contains("b.go"));
        row.presenter = "format".into();
        assert!(
            row.result_card(&json!({"language":"go","changed":["a.go"],"unchanged":[]}))
                .is_some()
        );
    }

    #[test]
    fn activity_keeps_nested_rows_and_cancels_only_the_matching_form() {
        let run = Run {
            session_id: "session".into(),
            turn_id: "turn".into(),
            run_id: "run".into(),
        };
        let activity = Activity::new(Weak::new(), Active::default(), run.session_id.clone());
        let presentation = json!({"headline":"Working", "summary":"Waiting for input",
            "content":[{"type":"progress","label":"Waiting"}]});
        assert!(vis_guest::runtime::services::activity_presentation(
            &presentation
        ));
        let row = |id: &str, state| Row {
            call: CallId(id.into()),
            operation: "tool".into(),
            presenter: "observation".into(),
            state,
            presentation: Some(presentation.clone()),
            bytes: 0,
        };
        *activity.projection.borrow_mut() = Some(Projection {
            form: (run.clone(), 1, 0),
            bytes: 0,
            rows: vec![
                row("parent", State::Running),
                row("nested", State::Succeeded),
            ],
        });
        let payload =
            |activity| json!({"turn_id":"turn","iteration":1,"form_index":0,"activity":activity});
        let before = activity
            .projection
            .borrow()
            .as_ref()
            .unwrap()
            .wire()
            .unwrap();
        let fields = payload(&before);
        vis_testkit::assert_schema("gateway", "block_activity_payload", &fields);
        assert_eq!(before["state"], "running");
        assert_eq!(
            before["counts"],
            json!({"running":1,"succeeded":1,"failed":0,"cancelled":0})
        );
        assert!(activity.cancel(&run, 1, 1).is_none());
        let after = activity.cancel(&run, 1, 0).unwrap();
        let fields = payload(&after);
        vis_testkit::assert_schema("gateway", "block_activity_payload", &fields);
        assert_eq!(after["state"], "cancelled");
        assert_eq!(after["rows"][0]["state"], "cancelled");
        assert_eq!(after["rows"][1]["state"], "succeeded");
        assert_eq!(after["rows"][1]["sequence"], 2);
        assert!(activity.cancel(&run, 1, 0).is_none());
        assert!(!vis_guest::runtime::services::activity_presentation(
            &json!({"headline":"Working", "summary":"Waiting", "content":[], "turn_id":"forged"})
        ));
    }
}
