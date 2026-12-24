//! Publish one Activity projection for the calls in an active session form.

use crate::store::guest_files::Active;
use serde_json::{Value, json};
use std::sync::{Arc, Weak};
use vis_codec::lock::Lock;
use vis_engine::driver::Run;
use vis_gateway_core::{ApiError, Gateway};
use vis_guest::CallId;

pub(in super::super) struct Activity {
    gateway: Weak<Gateway>,
    active: Active,
    sid: String,
    projection: Lock<Option<Projection>>,
    /// Held during a send, so that a client never gets an older view after a newer one.
    sending: tokio::sync::Mutex<()>,
}

type Form = (Run, u64, usize);
const MAX_ROWS: usize = 64;
const MAX_PRESENTATION: usize = 256 * 1024;

struct Projection {
    native: Option<Value>,
    form: Form,
    rows: Vec<Row>,
    bytes: usize,
    /// A change that no client got yet.
    unsent: bool,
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
    preview: Option<Value>,
    presentation: Option<Value>,
    bytes: usize,
}

pub(in super::super) struct Scope<'a>(&'a Activity, &'a CallId);

impl Scope<'_> {
    /// Show the selection before the worker starts. A worker's own card always wins.
    pub(in super::super) async fn show_tests(&self, args: &vis_guest::runtime::Object) {
        {
            let mut slot = self.0.projection.lock();
            let Some(row) = slot
                .as_mut()
                .and_then(|p| p.rows.iter_mut().find(|r| r.call == *self.1))
            else {
                return;
            };
            let Some(label) = row.test_label(args) else {
                return;
            };
            row.preview = Some(json!({"headline": label, "summary": "", "content": []}));
        }
        let _ = self.0.emit(self.1, State::Running, None).await;
    }

    pub(in super::super) async fn finish(&self, state: State, result: Option<&Value>) {
        let card = result.and_then(|value| {
            let slot = self.0.projection.lock();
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
    fn shown(&self) -> Option<&Value> {
        self.presentation.as_ref().or(self.preview.as_ref())
    }

    fn test_label(&self, args: &vis_guest::runtime::Object) -> Option<String> {
        if self.presenter != "tests" {
            return None;
        }
        let language = match self.operation.as_str() {
            "rs.run_tests" => "Rust",
            "clj.run_tests" => "Clojure",
            "js.run_tests" => "JavaScript",
            "py.run_tests" => "Python",
            _ => return None,
        };
        let mut label = language.to_owned();
        if let Some(target) = ["package", "cwd"]
            .into_iter()
            .filter_map(|key| args.get(key)?.as_str())
            .map(str::trim)
            .find(|s| !s.is_empty() && *s != ".")
        {
            let name = target
                .trim_end_matches(['/', '\\'])
                .rsplit(['/', '\\'])
                .next()?;
            if !name.is_empty() && !name.contains(char::is_control) {
                label.push_str(" · ");
                label.extend(name.chars().take(96));
            }
        }
        Some(label)
    }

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
        let label = self
            .preview
            .as_ref()
            .and_then(|p| p["headline"].as_str())
            .unwrap_or(&self.operation);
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
    pub(in super::super) fn new(gateway: Weak<Gateway>, active: Active, sid: String) -> Arc<Self> {
        Arc::new(Self {
            gateway,
            active,
            sid,
            projection: Lock::default(),
            sending: tokio::sync::Mutex::default(),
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
        let mut projection = self.projection.lock();
        if projection.as_ref().is_some_and(|old| old.form != form) {
            *projection = None;
        }
        let p = projection.get_or_insert_with(|| Projection {
            native: None,
            form,
            rows: Vec::new(),
            bytes: 0,
            unsent: false,
        });
        if p.rows.len() == MAX_ROWS {
            return None;
        }
        p.rows.push(Row {
            call: call.clone(),
            operation: operation.into(),
            presenter: presenter.into(),
            state: State::Running,
            preview: None,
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
        Ok(json!(self.projection.lock().as_ref().is_some_and(|p| {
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
        {
            let mut slot = self.projection.lock();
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
            let changed = new.is_some() || row.shown().is_some();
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
            p.unsent = true;
        }
        self.send().await?;
        Ok(true)
    }

    pub(in super::super) async fn native(&self, view: Value) {
        let Some(form) = self.active.form(&self.sid) else {
            return;
        };
        {
            let mut slot = self.projection.lock();
            if slot.as_ref().is_some_and(|p| p.form != form) {
                *slot = None;
            }
            let p = slot.get_or_insert_with(|| Projection {
                native: None,
                form,
                rows: Vec::new(),
                bytes: 0,
                unsent: false,
            });
            p.native = Some(view);
            p.unsent = true;
        }
        let _ = self.send().await;
    }

    /// Send the newest view. Calls that waited for the same view send nothing.
    async fn send(&self) -> Result<(), ApiError> {
        let _sending = self.sending.lock().await;
        let Some(fields) = self.unsent() else {
            return Ok(());
        };
        if let Some(gw) = self.gateway.upgrade() {
            gw.services()
                .events
                .block_activity(&self.sid, fields)
                .await?;
        }
        Ok(())
    }

    fn unsent(&self) -> Option<vis_events::Fields> {
        let mut slot = self.projection.lock();
        let p = slot.as_mut()?;
        std::mem::take(&mut p.unsent).then(|| p.fields())?
    }

    pub(in super::super) fn finish(&self, receipt: &mut Option<Value>) {
        let Some(mut projection) = self.projection.lock().take() else {
            return;
        };
        if self.active.form(&self.sid).as_ref() != Some(&projection.form) {
            return;
        }
        projection.cancel_running();
        let native = receipt.take().or_else(|| projection.native.take());
        *receipt = projection.wire(native);
    }

    /// The driver reads the last projection after it revokes the form, before turn end.
    pub(in super::super) fn cancel(
        &self,
        run: &Run,
        iteration: u64,
        index: usize,
    ) -> Option<Value> {
        let mut slot = self.projection.lock();
        let (old, step, form) = &slot.as_ref()?.form;
        if old != run || *step != iteration || *form != index {
            return None;
        }
        let mut p = slot.take()?;
        p.cancel_running();
        let native = p.native.take();
        p.wire(native)
    }
}

impl Projection {
    fn fields(&self) -> Option<vis_events::Fields> {
        let activity = self.wire(self.native.clone())?;
        let (run, iteration, index) = &self.form;
        Some(vis_events::Fields::from_iter([
            ("turn_id".into(), json!(run.turn_id)),
            ("iteration".into(), json!(iteration)),
            ("form_index".into(), json!(index)),
            ("activity".into(), activity),
        ]))
    }

    fn cancel_running(&mut self) {
        if let Some(native) = self.native.as_mut()
            && let Some(rows) = native["rows"].as_array_mut()
        {
            for row in rows {
                if row["state"] == "running" {
                    row["state"] = json!("cancelled");
                }
            }
            let running = native["counts"]["running"].as_u64().unwrap_or_default();
            if running > 0 {
                let cancelled = native["counts"]["cancelled"].as_u64().unwrap_or_default();
                native["counts"]["cancelled"] = json!(cancelled.saturating_add(running));
                native["counts"]["running"] = json!(0);
                if native["counts"]["failed"] == 0 {
                    native["state"] = json!("cancelled");
                } else {
                    native["state"] = json!("failed");
                }
            }
        }
        for row in &mut self.rows {
            if row.state == State::Running {
                row.state = State::Cancelled;
            }
        }
    }

    fn wire(&self, native: Option<Value>) -> Option<Value> {
        if !self.rows.iter().any(|row| row.shown().is_some()) {
            return native;
        }
        let mut rows = Vec::new();
        let mut counts = [0; 4];
        if let Some(mut native) = native {
            for (count, key) in counts.iter_mut().zip(STATES) {
                *count = native
                    .get("counts")
                    .and_then(|counts| counts.get(key))
                    .and_then(Value::as_u64)
                    .unwrap_or_default();
            }
            rows = std::mem::take(native.get_mut("rows")?.as_array_mut()?);
        }
        let offset = rows.len();
        rows.extend(self.rows.iter().enumerate().filter_map(|(idx, row)| {
            let presentation = row.shown()?;
            let state = row.state as usize;
            if let Some(count) = counts.get_mut(state) {
                *count += 1;
            }
            let sequence = offset.saturating_add(idx).saturating_add(1);
            Some(json!({"id":row.call.0,"sequence":sequence,"operation":row.operation,"presenter":row.presenter,
                "signal":"generic","state":STATES.get(state),"summary":"","resources":[],"evidence":[],
                "presentation":presentation}))
        }));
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
            preview: None,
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

    fn is_waiting(work: std::pin::Pin<&mut impl Future>) -> bool {
        let mut cx = std::task::Context::from_waker(std::task::Waker::noop());
        work.poll(&mut cx).is_pending()
    }

    #[tokio::test]
    async fn native_shell_and_extension_share_the_active_form_until_cancel() {
        let active = Active::default();
        let activity = Activity::new(Weak::new(), active.clone(), "session".into());
        let invocation = vis_engine::driver::Invocation {
            run: Run {
                session_id: "session".into(),
                turn_id: "turn".into(),
                run_id: "run".into(),
            },
            iteration: 1,
            index: 0,
            call: vis_llm_providers::canonical::ToolCall {
                id: "call".into(),
                name: "py3".into(),
                input: json!({}),
            },
            source: String::new(),
            provider: None,
        };
        let owner = active.begin(&invocation);
        let view = |summary| {
            json!({"state":"running","counts":{"running":1,"failed":0,"succeeded":0,"cancelled":0},
            "rows":[{"id":"call-1","sequence":1,"operation":"bash","presenter":"shell","signal":"external",
            "state":"running","summary":summary,"resources":[],"evidence":[]}]})
        };
        let native = view("cargo test");
        {
            // Two changes wait for a send in progress. The next send has only the newest.
            let sending = activity.sending.lock().await;
            let older = activity.native(view("cargo"));
            let newer = activity.native(native.clone());
            let mut both = std::pin::pin!(async { tokio::join!(older, newer) });
            assert!(is_waiting(both.as_mut()));
            assert_eq!(activity.unsent().unwrap()["activity"], native);
            drop(sending);
            both.await;
            assert!(activity.unsent().is_none());
        }
        let fields = || {
            activity
                .projection
                .lock()
                .as_ref()
                .unwrap()
                .fields()
                .unwrap()
        };
        assert_eq!(fields()["activity"], native);
        assert_eq!(fields()["turn_id"], "turn");
        assert_eq!(fields()["iteration"], 1);
        assert_eq!(fields()["form_index"], 0);
        let call = CallId("test-tool".into());
        let tool = activity
            .begin(
                &call,
                "js.run_tests",
                &json!({"activity":{"presenter":"tests"}}),
            )
            .unwrap();
        let result = json!({"language":"js","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true,"freshness":"stable"});
        tool.finish(State::Succeeded, Some(&result)).await;
        let mixed = fields();
        assert_eq!(mixed["activity"]["rows"][0]["id"], "call-1");
        assert_eq!(mixed["activity"]["rows"][1]["id"], "test-tool");
        assert_eq!(mixed["activity"]["counts"]["running"], 1);
        assert_eq!(mixed["activity"]["counts"]["succeeded"], 1);
        drop(owner);
        let cancelled = activity.cancel(&invocation.run, 1, 0).unwrap();
        assert_eq!(cancelled["rows"][0]["id"], "call-1");
        assert_eq!(cancelled["rows"][0]["state"], "cancelled");
        assert_eq!(cancelled["rows"][1]["state"], "succeeded");
        assert_eq!(cancelled["counts"]["running"], 0);
        assert_eq!(cancelled["counts"]["cancelled"], 1);
    }

    #[tokio::test]
    async fn finished_activity_keeps_tests_beside_native_calls() {
        let active = Active::default();
        let activity = Activity::new(Weak::new(), active.clone(), "session".into());
        let _owner = active.begin(&vis_engine::driver::Invocation {
            run: Run {
                session_id: "session".into(),
                turn_id: "turn".into(),
                run_id: "run".into(),
            },
            iteration: 1,
            index: 0,
            call: vis_llm_providers::canonical::ToolCall {
                id: "call".into(),
                name: "py3".into(),
                input: json!({}),
            },
            source: String::new(),
            provider: None,
        });
        let call = CallId("tests".into());
        let declared = json!({"activity":{"presenter":"tests"}});
        let rust = activity.begin(&call, "rs.run_tests", &declared).unwrap();
        rust.show_tests(json!({"package":"vis-lang"}).as_object().unwrap())
            .await;
        let other = CallId("other".into());
        let clj = activity.begin(&other, "clj.run_tests", &declared).unwrap();
        clj.show_tests(json!({"cwd":"/private/work/project"}).as_object().unwrap())
            .await;
        {
            let slot = activity.projection.lock();
            let rows = &slot.as_ref().unwrap().rows;
            assert_eq!(rows[0].shown().unwrap()["headline"], "Rust · vis-lang");
            assert_eq!(rows[1].shown().unwrap()["headline"], "Clojure · project");
            assert!(vis_guest::runtime::services::activity_presentation(
                rows[0].shown().unwrap()
            ));
        }
        let live = activity.projection.lock().as_ref().unwrap().wire(None);
        activity.finish(&mut None);
        assert_eq!(live.unwrap()["counts"]["running"], 2);
        let run_tests = || {
            activity
                .begin(
                    &call,
                    "js.run_tests",
                    &json!({"activity":{"presenter":"tests"}}),
                )
                .unwrap()
        };
        let result = json!({"language":"js","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true});
        let started = run_tests();
        started.show_tests(&vis_guest::runtime::Object::new()).await;
        started.finish(State::Succeeded, Some(&result)).await;
        let mut only = None;
        activity.finish(&mut only);
        assert_eq!(only.unwrap()["rows"][0]["id"], "tests");
        let started = run_tests();
        started.show_tests(&vis_guest::runtime::Object::new()).await;
        started.finish(State::Succeeded, Some(&result)).await;
        let mut receipt = Some(
            json!({"state":"failed","counts":{"running":0,"failed":1,"succeeded":0,"cancelled":0},
            "rows":[{"id":"call-1","sequence":1,"operation":"patch","presenter":"patch","signal":"mutation","state":"failed","summary":"","resources":[],"evidence":[]}]}),
        );
        activity.finish(&mut receipt);
        let receipt = receipt.unwrap();
        assert_eq!(receipt["rows"][1]["presentation"]["summary"], "3 passed");
        assert_eq!(receipt["rows"][1]["presentation"]["headline"], "JavaScript");
        assert_eq!(receipt["rows"][1]["sequence"], 2);
        assert_eq!(receipt["rows"][0]["id"], "call-1");
        assert_eq!(receipt["state"], "failed");
        assert_eq!(receipt["counts"]["succeeded"], 1);
        vis_testkit::assert_schema("activity", "projection", &receipt);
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
            preview: None,
            presentation: Some(presentation.clone()),
            bytes: 0,
        };
        *activity.projection.lock() = Some(Projection {
            native: None,
            form: (run.clone(), 1, 0),
            bytes: 0,
            unsent: false,
            rows: vec![
                row("parent", State::Running),
                row("nested", State::Succeeded),
            ],
        });
        let before = activity
            .projection
            .lock()
            .as_ref()
            .unwrap()
            .wire(None)
            .unwrap();
        vis_testkit::assert_schema("activity", "projection", &before);
        assert_eq!(before["state"], "running");
        assert_eq!(
            before["counts"],
            json!({"running":1,"succeeded":1,"failed":0,"cancelled":0})
        );
        assert!(activity.cancel(&run, 1, 1).is_none());
        let after = activity.cancel(&run, 1, 0).unwrap();
        vis_testkit::assert_schema("activity", "projection", &after);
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
