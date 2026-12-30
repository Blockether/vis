//! Publish one Activity projection for the calls in an active session form.

use crate::store::guest_files::Active;
use serde::{Deserialize, de::IgnoredAny};
use serde_json::Value;
use std::sync::{Arc, Weak};
use vis_codec::lock::Lock;
use vis_contract::{
    ACTIVITY_EVENT_BYTES,
    activity::{self, Presentation, Presenter, Projection, Signal, State},
    extension::Tool,
    foreign,
    worker::CallId,
};
use vis_engine::driver::Run;
use vis_gateway_core::{ApiError, Gateway, services::BlockActivity};
use vis_tools::worker::HostValue;

pub(in super::super) struct Activity {
    gateway: Weak<Gateway>,
    active: Active,
    sid: String,
    block: Lock<Option<Block>>,
    /// Held during a send, so that a client never gets an older view after a newer one.
    sending: tokio::sync::Mutex<()>,
}

type Form = (Arc<Run>, u64, u64);
const MAX_ROWS: usize = 64;

/// The calls of the block that runs.
struct Block {
    native: Option<Projection>,
    form: Form,
    rows: Vec<Row>,
    bytes: usize,
    /// A change that no client got yet.
    unsent: bool,
}

struct Row {
    call: CallId,
    operation: String,
    presenter: Presenter,
    state: State,
    preview: Option<Presentation>,
    presentation: Option<Presentation>,
    bytes: usize,
}

pub(in super::super) struct Scope<'a>(&'a Activity, &'a CallId);

impl Scope<'_> {
    /// Show the selection before the worker starts. A worker's own card always wins.
    pub(in super::super) async fn show_tests(&self, args: &vis_contract::open::Object) {
        {
            let mut slot = self.0.block.lock();
            let Some(row) = slot
                .as_mut()
                .and_then(|p| p.rows.iter_mut().find(|r| r.call == *self.1))
            else {
                return;
            };
            let Some(label) = row.test_label(args) else {
                return;
            };
            row.preview = Some(Presentation::new(label, String::new(), Vec::new()));
        }
        let _ = self.0.emit(self.1, State::Running, None).await;
    }

    pub(in super::super) async fn finish(&self, state: State, result: Option<&Value>) {
        let card = result.and_then(|value| {
            let slot = self.0.block.lock();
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
    /// The row that a client gets, when there is something to show.
    fn card(&self, sequence: u64) -> Option<activity::Row> {
        let mut row = activity::Row::quiet(self.operation.clone(), Signal::Generic, String::new());
        row.presentation = Some(self.shown()?.clone());
        row.id.clone_from(&self.call.0);
        row.sequence = sequence;
        row.presenter = self.presenter;
        row.state = self.state;
        Some(row)
    }

    fn shown(&self) -> Option<&Presentation> {
        self.presentation.as_ref().or(self.preview.as_ref())
    }

    fn test_label(&self, args: &vis_contract::open::Object) -> Option<String> {
        if self.presenter != Presenter::Tests {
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
        let chosen = foreign::view::<Selection>(args);
        if let Some(target) = [&chosen.package, &chosen.cwd]
            .into_iter()
            .flatten()
            .map(String::as_str)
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
    fn result_card(&self, value: &Value) -> Option<(Presentation, usize)> {
        use vis_tools::language::presentation as view;
        if self.presentation.is_some()
            || !matches!(
                self.presenter,
                Presenter::Tests | Presenter::Format | Presenter::Lint
            )
        {
            return None;
        }
        let grouped: Grouped<'_> = fields(value)?;
        let rows = [&grouped.failures, &grouped.diagnostics];
        let mut budget = ACTIVITY_EVENT_BYTES;
        for row in rows.into_iter().flatten().flatten() {
            budget = budget.checked_sub(row.expanded()?)?;
        }
        let label = self
            .preview
            .as_ref()
            .map_or(self.operation.as_str(), |card| card.headline.as_str());
        let card = match self.presenter {
            Presenter::Tests => view::test_presentation(label, &fields(value)?),
            Presenter::Format => view::format_presentation(label, &fields(value)?),
            Presenter::Lint if grouped.errors.is_some() => {
                view::lint_presentation(label, &fields(value)?)
            }
            Presenter::Lint => view::syntax_presentation(label, &fields(value)?),
            Presenter::Generic
            | Presenter::Shell
            | Presenter::Patch
            | Presenter::Observation
            | Presenter::Repl
            | Presenter::List => return None,
        };
        let bytes = vis_codec::wire::json_len(&card);
        (bytes <= ACTIVITY_EVENT_BYTES).then_some((card, bytes))
    }
}

/// The fields of a language result: the attributes of a guest object, or a bare record.
fn fields<'a, T: Deserialize<'a>>(value: &'a Value) -> Option<T> {
    #[derive(Deserialize)]
    struct Object<T> {
        #[serde(rename = "__vis_attrs__")]
        attrs: T,
    }
    Object::deserialize(value)
        .map(|object| object.attrs)
        .or_else(|_| T::deserialize(value))
        .ok()
}

/// What the arguments of a test run select.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Selection {
    #[serde(deserialize_with = "foreign::string")]
    package: Option<String>,
    #[serde(deserialize_with = "foreign::string")]
    cwd: Option<String>,
}

/// The findings of a language tool, read by reference before they expand.
#[derive(Deserialize)]
struct Grouped<'a> {
    #[serde(borrow)]
    failures: Option<Vec<Finding<'a>>>,
    #[serde(borrow)]
    diagnostics: Option<Vec<Finding<'a>>>,
    errors: Option<IgnoredAny>,
}

#[derive(Deserialize)]
struct Finding<'a> {
    message: Option<&'a str>,
    rule: Option<&'a str>,
    /// The other places of the same finding.
    also: Option<Vec<IgnoredAny>>,
}

impl Finding<'_> {
    /// The bytes that the other places add to a card.
    fn expanded(&self) -> Option<usize> {
        let size = |text: Option<&str>| text.map_or(0, str::len);
        let bytes = size(self.message).checked_add(size(self.rule))?;
        self.also.as_ref().map_or(0, Vec::len).checked_mul(bytes)
    }
}

/// A card that keeps the limits of the contract, and its size.
fn read_card(card: Value) -> Option<(Presentation, usize)> {
    if !vis_contract::services::activity_presentation(&card) {
        return None;
    }
    let bytes = vis_codec::wire::canonical_json_str(&card).len();
    Some((Presentation::deserialize(card).ok()?, bytes))
}

impl Activity {
    pub(in super::super) fn new(gateway: Weak<Gateway>, active: Active, sid: String) -> Arc<Self> {
        Arc::new(Self {
            gateway,
            active,
            sid,
            block: Lock::default(),
            sending: tokio::sync::Mutex::default(),
        })
    }

    pub(in super::super) fn begin<'a>(
        &'a self,
        call: &'a CallId,
        operation: &str,
        tool: &Tool,
    ) -> Option<Scope<'a>> {
        let form = self.active.form(&self.sid)?;
        let activity = tool.activity.as_ref();
        let presenter = activity.map_or(Presenter::Generic, |activity| activity.presenter);
        let mut block = self.block.lock();
        if block.as_ref().is_some_and(|old| old.form != form) {
            *block = None;
        }
        let p = block.get_or_insert_with(|| Block {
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
            presenter,
            state: State::Running,
            preview: None,
            presentation: None,
            bytes: 0,
        });
        Some(Scope(self, call))
    }

    pub(super) async fn publish(
        &self,
        call: &CallId,
        payload: Value,
    ) -> Result<HostValue, ApiError> {
        if let Some(card) = read_card(payload) {
            return self
                .emit(call, State::Running, Some(card))
                .await
                .map(HostValue::new);
        }
        Ok(HostValue::new(self.block.lock().as_ref().is_some_and(
            |p| {
                p.rows
                    .iter()
                    .any(|row| row.call == *call && row.state == State::Running)
            },
        )))
    }

    async fn emit(
        &self,
        call: &CallId,
        state: State,
        new: Option<(Presentation, usize)>,
    ) -> Result<bool, ApiError> {
        {
            let mut slot = self.block.lock();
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
                if bytes > ACTIVITY_EVENT_BYTES || size > 2 * ACTIVITY_EVENT_BYTES {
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

    pub(in super::super) async fn native(&self, view: Projection) {
        let Some(form) = self.active.form(&self.sid) else {
            return;
        };
        {
            let mut slot = self.block.lock();
            if slot.as_ref().is_some_and(|p| p.form != form) {
                *slot = None;
            }
            let p = slot.get_or_insert_with(|| Block {
                native: None,
                form,
                rows: Vec::new(),
                bytes: 0,
                unsent: false,
            });
            p.native = Some(view);
            p.unsent = true;
        }
        drop(self.send().await);
    }

    /// Send the newest view. Calls that waited for the same view send nothing.
    async fn send(&self) -> Result<(), ApiError> {
        let _sending = self.sending.lock().await;
        let Some(change) = self.unsent() else {
            return Ok(());
        };
        if let Some(gw) = self.gateway.upgrade() {
            gw.services()
                .events
                .block_activity(&self.sid, change)
                .await?;
        }
        Ok(())
    }

    fn unsent(&self) -> Option<BlockActivity> {
        let mut slot = self.block.lock();
        let p = slot.as_mut()?;
        std::mem::take(&mut p.unsent).then(|| p.change())?
    }

    pub(in super::super) fn finish(&self, receipt: &mut Option<Projection>) {
        let Some(mut block) = self.block.lock().take() else {
            return;
        };
        if self.active.form(&self.sid).as_ref() != Some(&block.form) {
            return;
        }
        block.cancel_running();
        let native = receipt.take().or_else(|| block.native.take());
        *receipt = block.view(native);
    }

    /// The driver reads the last projection after it revokes the form, before turn end.
    pub(in super::super) fn cancel(
        &self,
        run: &Run,
        iteration: u64,
        index: u64,
    ) -> Option<Projection> {
        let mut slot = self.block.lock();
        let (old, step, form) = &slot.as_ref()?.form;
        if **old != *run || *step != iteration || *form != index {
            return None;
        }
        let mut p = slot.take()?;
        p.cancel_running();
        let native = p.native.take();
        p.view(native)
    }
}

impl Block {
    fn change(&self) -> Option<BlockActivity> {
        let (_, position, index) = &self.form;
        Some(BlockActivity {
            position: *position,
            index: *index,
            activity: self.view(self.native.clone())?,
        })
    }

    fn cancel_running(&mut self) {
        let cancel = |state: &mut State| {
            if *state == State::Running {
                *state = State::Cancelled;
            }
        };
        if let Some(mut native) = self.native.take() {
            for row in &mut native.rows {
                cancel(&mut row.state);
            }
            self.native = Projection::of(native.rows);
        }
        for row in &mut self.rows {
            cancel(&mut row.state);
        }
    }

    /// The calls of the built-in tools, then the cards of the extensions.
    fn view(&self, native: Option<Projection>) -> Option<Projection> {
        if !self.rows.iter().any(|row| row.shown().is_some()) {
            return native;
        }
        let mut rows = native.map(|native| native.rows).unwrap_or_default();
        let first = u64::try_from(rows.len()).ok()?.saturating_add(1);
        let cards = self.rows.iter().zip(first..);
        rows.extend(cards.filter_map(|(row, sequence)| row.card(sequence)));
        Projection::of(rows)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn tests_tool() -> Tool {
        serde_json::from_value(json!({"id":"run_tests","doc":"Run tests.","parameters":[],
            "result":true,"activity":{"presenter":"tests"}}))
        .unwrap()
    }

    use vis_contract::activity::Verdict;

    #[test]
    fn language_activity_uses_the_result_unless_the_worker_published_its_own() {
        let mut row = Row {
            call: CallId("tests".into()),
            operation: "run_tests".into(),
            presenter: Presenter::Tests,
            state: State::Running,
            preview: None,
            presentation: None,
            bytes: 0,
        };
        let result = json!({"language":"go","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true});
        let (card, _) = row.result_card(&result).unwrap();
        assert_eq!(card.summary, "3 passed");
        let record = json!({"__vis_object__":"TestResult", "__vis_attrs__":result, "__vis_text__":"3 passed"});
        assert_eq!(row.result_card(&record).unwrap().0, card);
        assert_eq!(card.verdict, Some(Verdict::Passed));
        assert!(row.result_card(&json!({"language":"go"})).is_none());
        row.presentation = Some(card);
        assert!(row.result_card(&result).is_none());
        row.presentation = None;
        row.presenter = Presenter::Lint;
        let lint = json!({"language":"go","files":2,"errors":2,"warnings":0,"is_clean":false,"diagnostics":[{"level":"error","message":"unused","path":"a.go","line":1,"column":1,"count":2,"also":[{"path":"b.go","line":2,"column":1,"position":1}]}]});
        let (card, _) = row.result_card(&lint).unwrap();
        assert_eq!(card.verdict, Some(Verdict::Failed));
        assert!(json!(card).to_string().contains("b.go"));
        row.presenter = Presenter::Format;
        assert!(
            row.result_card(&json!({"language":"go","changed":["a.go"],"unchanged":[]}))
                .is_some()
        );
    }

    fn native_call(
        operation: &str,
        presenter: Presenter,
        signal: Signal,
        state: State,
        summary: &str,
    ) -> Projection {
        let row = activity::Row {
            id: "call-1".into(),
            sequence: 1,
            presenter,
            state,
            ..activity::Row::quiet(operation.into(), signal, summary.into())
        };
        Projection::of(vec![row]).unwrap()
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
            }
            .into(),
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
            native_call(
                "bash",
                Presenter::Shell,
                Signal::External,
                State::Running,
                summary,
            )
        };
        let native = view("cargo test");
        {
            // Two changes wait for a send in progress. The next send has only the newest.
            let sending = activity.sending.lock().await;
            let older = activity.native(view("cargo"));
            let newer = activity.native(native.clone());
            let mut both = std::pin::pin!(async { tokio::join!(older, newer) });
            assert!(is_waiting(both.as_mut()));
            assert_eq!(activity.unsent().unwrap().activity, native);
            drop(sending);
            both.await;
            assert!(activity.unsent().is_none());
        }
        let change = || activity.block.lock().as_ref().unwrap().change().unwrap();
        let first = BlockActivity {
            position: 1,
            index: 0,
            activity: native,
        };
        assert_eq!(change(), first);
        let call = CallId("test-tool".into());
        let tool = activity
            .begin(&call, "js.run_tests", &tests_tool())
            .unwrap();
        let result = json!({"language":"js","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true,"freshness":"stable"});
        tool.finish(State::Succeeded, Some(&result)).await;
        let mixed = change().activity;
        assert_eq!(mixed.rows[0].id, "call-1");
        assert_eq!(mixed.rows[1].id, "test-tool");
        assert_eq!((mixed.counts.running, mixed.counts.succeeded), (1, 1));
        drop(owner);
        let cancelled = activity.cancel(&invocation.run, 1, 0).unwrap();
        assert_eq!(cancelled.rows[0].id, "call-1");
        assert_eq!(cancelled.rows[0].state, State::Cancelled);
        assert_eq!(cancelled.rows[1].state, State::Succeeded);
        assert_eq!(
            (cancelled.counts.running, cancelled.counts.cancelled),
            (0, 1)
        );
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
            }
            .into(),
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
        let declared = tests_tool();
        let rust = activity.begin(&call, "rs.run_tests", &declared).unwrap();
        rust.show_tests(json!({"package":"vis-lang"}).as_object().unwrap())
            .await;
        let other = CallId("other".into());
        let clj = activity.begin(&other, "clj.run_tests", &declared).unwrap();
        clj.show_tests(json!({"cwd":"/private/work/project"}).as_object().unwrap())
            .await;
        {
            let slot = activity.block.lock();
            let rows = &slot.as_ref().unwrap().rows;
            assert_eq!(rows[0].shown().unwrap().headline, "Rust · vis-lang");
            assert_eq!(rows[1].shown().unwrap().headline, "Clojure · project");
            assert!(vis_contract::services::activity_presentation(&json!(
                rows[0].shown()
            )));
        }
        let live = activity.block.lock().as_ref().unwrap().view(None);
        activity.finish(&mut None);
        assert_eq!(live.unwrap().counts.running, 2);
        let run_tests = || {
            activity
                .begin(&call, "js.run_tests", &tests_tool())
                .unwrap()
        };
        let result = json!({"language":"js","passed":3,"total":3,"failed":0,"skipped":0,"failures":[],"duration_ms":10,"is_passed":true});
        let started = run_tests();
        started.show_tests(&vis_contract::open::Object::new()).await;
        started.finish(State::Succeeded, Some(&result)).await;
        let mut only = None;
        activity.finish(&mut only);
        assert_eq!(only.unwrap().rows[0].id, "tests");
        let started = run_tests();
        started.show_tests(&vis_contract::open::Object::new()).await;
        started.finish(State::Succeeded, Some(&result)).await;
        let mut receipt = Some(native_call(
            "patch",
            Presenter::Patch,
            Signal::Mutation,
            State::Failed,
            "",
        ));
        activity.finish(&mut receipt);
        let receipt = json!(receipt);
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
        assert!(vis_contract::services::activity_presentation(&presentation));
        let row = |id: &str, state| Row {
            call: CallId(id.into()),
            operation: "tool".into(),
            presenter: Presenter::Observation,
            state,
            preview: None,
            presentation: Some(Presentation::deserialize(&presentation).unwrap()),
            bytes: 0,
        };
        *activity.block.lock() = Some(Block {
            native: None,
            form: (run.clone().into(), 1, 0),
            bytes: 0,
            unsent: false,
            rows: vec![
                row("parent", State::Running),
                row("nested", State::Succeeded),
            ],
        });
        let before = activity.block.lock().as_ref().unwrap().view(None).unwrap();
        let before = json!(before);
        vis_testkit::assert_schema("activity", "projection", &before);
        assert_eq!(before["state"], "running");
        assert_eq!(
            before["counts"],
            json!({"running":1,"succeeded":1,"failed":0,"cancelled":0})
        );
        assert!(activity.cancel(&run, 1, 1).is_none());
        let after = json!(activity.cancel(&run, 1, 0).unwrap());
        vis_testkit::assert_schema("activity", "projection", &after);
        assert_eq!(after["state"], "cancelled");
        assert_eq!(after["rows"][0]["state"], "cancelled");
        assert_eq!(after["rows"][1]["state"], "succeeded");
        assert_eq!(after["rows"][1]["sequence"], 2);
        assert!(activity.cancel(&run, 1, 0).is_none());
        assert!(!vis_contract::services::activity_presentation(
            &json!({"headline":"Working", "summary":"Waiting", "content":[], "turn_id":"forged"})
        ));
    }
}
