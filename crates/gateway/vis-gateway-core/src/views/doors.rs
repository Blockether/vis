//! What an owner of a view sends. Each door reads it once and passes a [`Command`] on.

use super::{
    EntryRef, ViewAnswer, ViewRegistry,
    comments::Place,
    invalid_patch, invalid_view, logic, materialize, nonblank,
    ops::{Patch, PatchBody},
    sent::{Exact, Misfit, Sent, fields},
};
use crate::{ApiError, Gateway};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::{Map, Value};
use vis_contract::view::{
    Anchor, AppIcon, AppScope, AppSurfaces, LiveView, Placement, SettlementReason, Shortcut,
    SubmissionStatus, SubmissionStep, ViewClose, ViewReply, ViewValidation, ViewWatch,
};

/// What an owner sends to open a view.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Opening {
    pub(crate) title: Sent<String>,
    pub(crate) nodes: Sent<Vec<Value>>,
    pub(crate) placement: Sent<String>,
    pub(crate) key: Sent<String>,
    pub(crate) scope: Sent<AppScope>,
    pub(crate) session_id: Sent<String>,
    pub(crate) surfaces: Sent<Exact<AppSurfaces>>,
    pub(crate) validators: Sent<Vec<String>>,
    state: Sent<Value>,
    timeout_ms: Sent<u64>,
    is_persistent: Sent<bool>,
    description: Sent<String>,
    source: Sent<String>,
    header: Sent<Vec<String>>,
    shortcuts: Sent<Exact<Vec<Shortcut>>>,
    icon: Sent<AppIcon>,
    settings_name: Sent<String>,
    agent_note: Sent<String>,
    id: Sent<IgnoredAny>,
    seq: Sent<IgnoredAny>,
    created_at: Sent<IgnoredAny>,
}

impl From<Misfit> for ApiError {
    fn from(_: Misfit) -> Self {
        invalid_view("the live View fields do not match the contract")
    }
}

impl Opening {
    /// `None` for JSON that is not an object.
    pub(crate) fn read(row: Value) -> Option<Self> {
        row.is_object().then(|| fields(row))
    }

    pub(crate) fn is_app(&self) -> bool {
        self.placement.value().map(String::as_str) == Some(Placement::Attachment.wire())
    }

    pub(crate) fn is_global(&self) -> bool {
        self.scope.value() == Some(&AppScope::Global)
    }

    /// True when the owner names no session, or the session `sid`.
    pub(crate) fn is_for(&self, sid: Option<&str>) -> bool {
        self.session_id.is_absent()
            || sid.is_some() && self.session_id.value().map(String::as_str) == sid
    }

    /// The bounds of an SDK request.
    pub(crate) fn is_strict(&self) -> bool {
        let place = self.placement.value().map(String::as_str);
        self.title.value().is_some_and(|title| !title.is_empty())
            && are_objects(&self.nodes)
            && are_ids(&self.validators)
            && (self.key.is_empty() || self.key.is_absent_or_long())
            && (self.placement.is_absent()
                || matches!(place, Some("session" | "global" | "attachment")))
    }

    /// Put the view of an SDK program beside the chat of its session. A program without a session
    /// opens a global app.
    pub(crate) fn place_for_sdk(&mut self, has_session: bool) {
        self.scope = Sent::Absent;
        let is_beside = matches!(
            self.placement.value().map(String::as_str),
            None | Some("session")
        );
        if !has_session {
            self.placement = Placement::Attachment.wire().to_owned().into();
            self.scope = AppScope::Global.into();
        } else if is_beside {
            self.placement = Placement::Panel.wire().to_owned().into();
        }
    }

    /// The new view without its id and its time.
    pub(super) fn into_view(
        self,
        sid: Option<&str>,
        extension: Option<String>,
    ) -> Result<LiveView, ApiError> {
        for (name, field) in [
            ("id", &self.id),
            ("seq", &self.seq),
            ("created_at", &self.created_at),
        ] {
            if !field.is_absent() {
                return Err(invalid_view(format!("the gateway supplies {name}")));
            }
        }
        let title = self.title.text().map(str::to_owned);
        let title = title.ok_or_else(|| invalid_view("a live view needs a non-blank :title"))?;
        let nodes = self.nodes.into_value().unwrap_or_default();
        let nodes = materialize::normalize_nodes(nodes, true)?;
        logic::check(self.state.value(), &nodes).map_err(invalid_view)?;
        let word = self.placement.value().map(String::as_str);
        let placement = Placement::from_wire(word.unwrap_or(Placement::Inline.wire()));
        let placement = placement
            .ok_or_else(|| invalid_view(":placement must be one of attachment, inline, panel"))?;
        let is_app = placement == Placement::Attachment;
        let key = self.key.text().map(str::to_owned);
        let is_named = key.is_some() && extension.is_some();
        if placement == Placement::Panel && !is_named {
            return Err(invalid_view(
                "a panel view needs an extension and a :key that names it",
            ));
        }
        if sid.is_none() && !(is_app && is_named) {
            return Err(invalid_view("a global app needs a :key that names it"));
        }
        let is_scoped = self.scope.is_empty() || is_app && self.scope.value().is_some();
        let is_kept = sid.is_none() && self.is_persistent.value().is_some();
        if !is_scoped || !is_kept && !self.is_persistent.is_absent() {
            return Err(invalid_view(
                "only a global app takes :is-persistent and only an app takes :scope",
            ));
        }
        let timeout = self
            .timeout_ms
            .fitting()
            .ok()
            .map(Option::unwrap_or_default);
        let timeout = timeout.filter(|ms| i64::try_from(*ms).is_ok());
        let timeout =
            timeout.ok_or_else(|| invalid_view(":timeout-ms must be a nonnegative integer"))?;
        let state = match self.state.fitting()? {
            None => None,
            Some(Value::Object(state)) => Some(state),
            Some(_) => return Err(Misfit.into()),
        };
        let channels = vec!["tui".into(), "app".into()];
        Ok(LiveView {
            description: self.description.fitting()?,
            source: self.source.fitting()?,
            header: self.header.fitting()?,
            shortcuts: self.shortcuts.fitting()?.map(|Exact(rows)| rows),
            icon: self.icon.fitting()?,
            surfaces: self.surfaces.fitting()?.map(|Exact(surfaces)| surfaces),
            settings_name: self.settings_name.fitting()?,
            agent_note: self.agent_note.fitting()?,
            is_persistent: self.is_persistent.into_value(),
            state,
            placement: Some(placement),
            key,
            extension: extension.filter(|_| placement != Placement::Inline),
            session_id: sid.map(Into::into),
            scope: sid.is_none().then_some(AppScope::Global),
            ..LiveView::new(String::new(), title, channels, nodes, timeout, 0, 0)
        })
    }
}

/// The nodes of an SDK request.
pub(super) fn are_objects(nodes: &Sent<Vec<Value>>) -> bool {
    let nodes = nodes.value().filter(|nodes| !nodes.is_empty());
    nodes.is_some_and(|nodes| nodes.iter().all(Value::is_object))
}

/// The validators of an SDK request.
pub(super) fn are_ids(validators: &Sent<Vec<String>>) -> bool {
    let ids = validators.value().filter(|ids| ids.len() <= 64);
    validators.is_absent() || ids.is_some_and(|ids| ids.iter().all(|id| !id.is_empty()))
}

/// How an owner closes its view.
#[derive(Debug)]
pub(crate) struct Ending {
    pub(super) reason: SettlementReason,
    pub(super) summary: Option<String>,
    pub(super) error: Option<String>,
    pub(super) artifact_id: Option<String>,
    pub(super) note: Option<String>,
    /// What the owner gets from its close instead of the full result. A person never sees it.
    pub(super) model_result: Option<String>,
}

impl Ending {
    pub(crate) const fn of(reason: SettlementReason) -> Self {
        Self {
            reason,
            summary: None,
            error: None,
            artifact_id: None,
            note: None,
            model_result: None,
        }
    }

    pub(super) fn completed(summary: &str) -> Self {
        let summary = Some(summary.to_owned());
        Self {
            summary,
            ..Self::of(SettlementReason::Completed)
        }
    }

    pub(super) fn read(row: Value) -> Result<Self, ApiError> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Body {
            reason: Sent<String>,
            summary: Sent<String>,
            error: Sent<String>,
            artifact_id: Sent<String>,
            model_result: Sent<String>,
            note: Sent<String>,
        }
        let body: Body = fields(row);
        let ending = Self::try_from(ViewClose {
            reason: body.reason.into_value(),
            summary: body.summary.into_value(),
            error: body.error.into_value(),
            artifact_id: body.artifact_id.into_value(),
            model_result: body.model_result.into_value(),
            ..ViewClose::default()
        })?;
        let note = filled(body.note.into_value());
        Ok(Self { note, ..ending })
    }
}

impl TryFrom<ViewClose> for Ending {
    type Error = ApiError;

    fn try_from(close: ViewClose) -> Result<Self, ApiError> {
        let reason = close.reason.as_deref().map(SettlementReason::from_wire);
        let reason = reason.unwrap_or(Some(SettlementReason::Completed));
        Ok(Self {
            reason: reason.ok_or_else(|| invalid_patch(":reason must name a live ending"))?,
            summary: filled(close.summary),
            error: filled(close.error),
            artifact_id: filled(close.artifact_id),
            note: None,
            model_result: filled(close.model_result),
        })
    }
}

pub(super) fn filled(text: Option<String>) -> Option<String> {
    let text = text?;
    nonblank(&text).map(str::to_owned)
}

/// A message that an owner adds to a thread.
#[derive(Debug)]
pub(crate) struct Reply {
    pub(super) node_id: String,
    pub(super) body: String,
    /// The submission that the message answers.
    pub(super) submission_id: Option<String>,
    pub(super) place: Place,
}

impl From<ViewReply> for Reply {
    fn from(reply: ViewReply) -> Self {
        Self {
            submission_id: filled(reply.submission_id),
            place: Place {
                thread_id: reply.thread_id,
                anchor: reply.anchor,
                item_id: reply.item_id,
            },
            node_id: reply.node_id,
            body: reply.body,
        }
    }
}

/// What an owner does with its open view.
#[derive(Debug)]
pub(crate) enum Command {
    State,
    Patch(Patch),
    Close(Ending),
    Archive,
    Validated(ViewValidation),
    Submission(SubmissionStep),
    Reply(Reply),
    Watch(ViewWatch),
    WatchResult {
        id: String,
        wait_ms: u64,
        is_cancelled: bool,
    },
}

/// The message of an extension or an app about its view.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Envelope {
    pub(crate) op: Sent<String>,
    pub(crate) view_id: Sent<String>,
    pub(crate) view: Value,
    pub(crate) validators: Sent<Vec<String>>,
    pub(super) on_event: Sent<String>,
    pub(super) hooks: Sent<Exact<Hooks>>,
    pub(super) is_worker_listener: Sent<bool>,
    pub(crate) watch_id: Sent<String>,
    pub(crate) after: Sent<u64>,
    pub(crate) after_seq: Sent<u64>,
    pub(crate) timeout_ms: Sent<u64>,
    pub(crate) public_only: Sent<bool>,
    nodes: Sent<Vec<Value>>,
    patch: Value,
    ending: Value,
    request_id: Sent<String>,
    errors: Sent<Map<String, Value>>,
    submission_id: Sent<String>,
    status: Sent<String>,
    note: Sent<String>,
    node_id: Sent<String>,
    body: Sent<String>,
    thread_id: Sent<String>,
    item_id: Sent<String>,
    anchor: Sent<Exact<Anchor>>,
}

/// The callbacks of the owner that Vis calls without an event.
#[derive(Debug, serde::Serialize, Deserialize)]
pub(super) struct Hooks {
    pub(super) reload: String,
}

impl Envelope {
    /// The nodes or the operations of a patch, with the validators beside them.
    fn patch(self) -> PatchBody {
        let mut body: PatchBody = if self.nodes.is_absent() {
            fields(self.patch)
        } else {
            PatchBody::nodes(self.nodes)
        };
        if !self.validators.is_absent() {
            body.validators = self.validators;
        }
        body
    }

    /// The command `verb`, or `None` for one that a door reads itself.
    pub(crate) fn command(self, verb: &str) -> Result<Option<Command>, ApiError> {
        Ok(Some(match verb {
            "state" => Command::State,
            "archive" => Command::Archive,
            "patch" => Command::Patch(Patch::read(self.patch())?),
            "close" => Command::Close(Ending::read(self.ending)?),
            "validated" => Command::Validated(self.validation()?),
            "submission" => Command::Submission(self.step()?),
            "reply" => Command::Reply(Reply {
                submission_id: self.submission_id.text().map(str::to_owned),
                place: Place {
                    thread_id: placed(self.thread_id, "thread_id must be text")?,
                    item_id: placed(self.item_id, "item_id must be text")?,
                    anchor: placed(self.anchor, "anchor must name a line of a diff")?
                        .map(|Exact(anchor)| anchor),
                },
                node_id: self.node_id.into_value().unwrap_or_default(),
                body: self.body.into_value().unwrap_or_default(),
            }),
            _ => return Ok(None),
        }))
    }

    fn validation(self) -> Result<ViewValidation, ApiError> {
        let id = self.request_id.text().map(str::to_owned);
        let errors = self.errors.into_value().unwrap_or_default().into_iter();
        let errors = errors.filter_map(|(id, message)| match message {
            Value::String(message) => Some((id, message)),
            _ => None,
        });
        Ok(ViewValidation {
            request_id: id.ok_or_else(|| invalid_patch("request_id must name a validation"))?,
            errors: errors.collect(),
        })
    }

    fn step(self) -> Result<SubmissionStep, ApiError> {
        let id = self.submission_id.into_value();
        let id = id.ok_or_else(|| invalid_patch("no such submission"))?;
        let status = self.status.value().map(String::as_str);
        let status = status.and_then(SubmissionStatus::from_wire);
        let status = status.ok_or_else(|| invalid_patch("status must name a submission status"))?;
        let mut step = SubmissionStep::new(id, status);
        step.note = self.note.into_value();
        Ok(step)
    }
}

/// A field that says where a reply goes. Its sender can leave it out.
fn placed<T>(sent: Sent<T>, why: &str) -> Result<Option<T>, ApiError> {
    if sent.is_empty() {
        return Ok(None);
    }
    sent.fitting().map_err(|_| invalid_patch(why))
}

impl ViewRegistry {
    pub(crate) async fn run(
        &self,
        gw: &Gateway,
        entry: EntryRef,
        command: Command,
    ) -> Result<ViewAnswer, ApiError> {
        Ok(match command {
            Command::State => ViewAnswer::State(entry.state().into()),
            Command::Patch(patch) => self.patch(gw, &entry, patch).await?.into(),
            Command::Close(ending) => self.close(gw, &entry, ending, false).await?.into(),
            Command::Archive => ViewAnswer::Archived(self.archive(gw, &entry).await?),
            Command::Validated(verdict) => {
                ViewAnswer::Validated(self.validate(gw, &entry, verdict))
            }
            Command::Submission(step) => self.submission(gw, &entry, step).await?,
            Command::Reply(reply) => self.reply(gw, &entry, reply).await?,
            Command::Watch(watch) => ViewAnswer::Watch(self.watch(gw, entry, watch)?.into()),
            Command::WatchResult {
                id,
                wait_ms,
                is_cancelled,
            } => {
                let reply = self.watch_result(gw, &entry, &id, wait_ms, is_cancelled);
                ViewAnswer::Watch(reply.await.into())
            }
        })
    }
}
