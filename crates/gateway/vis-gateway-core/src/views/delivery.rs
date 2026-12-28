//! How a Send reaches the owner of its app. The receipt says `delivered` after the owner read the
//! event, or after its callback returned. Until then the Send waits for the next owner.

use super::{Edit, Entry, EntryRef, Feed, Owner, ViewRegistry, comments::send_text, ops::Op};
use crate::{
    ApiError, Gateway,
    events::ViewReader,
    ports::Clock,
    services::{ApiFuture, Events},
    store::Store,
    turns::{Call, Operation, Query, Submission as Message},
};
use std::sync::Arc;
use vis_contract::{
    open::Object,
    view::{LiveView, Submission, SubmissionStatus, ViewEvent, ViewEventKind, ViewEvents},
};

/// Where a change of a view goes. A reader and a callback outlive their request, so they keep a
/// copy.
#[derive(Clone)]
pub(super) struct Desk {
    pub(super) views: Arc<ViewRegistry>,
    pub(super) clock: Arc<dyn Clock>,
    pub(super) store: Arc<dyn Store>,
    pub(super) events: Arc<dyn Events>,
}

impl Desk {
    pub(super) fn of(gw: &Gateway) -> Self {
        let services = gw.services();
        Self {
            views: gw.views().clone(),
            clock: gw.ports().clock.clone(),
            store: services.store.clone(),
            events: services.events.clone(),
        }
    }

    /// The next events for the owner of `entry`. The owner has the Sends in them now.
    pub(super) async fn read(
        &self,
        entry: &Entry,
        after: u64,
        wait_ms: u64,
        is_public: bool,
    ) -> ViewEvents {
        let mut page = entry.page(after, wait_ms, is_public, &*self.clock).await;
        let sends = page.events.iter().filter_map(send_id);
        let sends: Vec<_> = sends.map(str::to_owned).collect();
        let seq = self.delivered(entry, &sends).await;
        // The receipt is no news for its reader. Another change since the page is.
        if seq.is_some() && seq == page.seq.and_then(|seen| seen.checked_add(1)) {
            page.seq = seq;
        }
        page
    }

    /// The owner has the Sends `ids`. The value is the new sequence of the view.
    async fn delivered(&self, entry: &Entry, ids: &[String]) -> Option<u64> {
        self.moved(entry, ids, SubmissionStatus::Delivered, None)
            .await
    }

    /// Move the receipts of the Sends `ids` that no owner has to `status`.
    async fn moved(
        &self,
        entry: &Entry,
        ids: &[String],
        status: SubmissionStatus,
        note: Option<String>,
    ) -> Option<u64> {
        if ids.is_empty() || !entry.is_app() {
            return None;
        }
        let now = self.clock.wall_ms();
        let make = |view: &LiveView| {
            let rows = accepted(view).filter(|row| ids.contains(&row.id));
            let ops = rows.map(|row| {
                Op::submission(Submission {
                    status,
                    updated_at: now,
                    note: note.clone(),
                    ..row.clone()
                })
            });
            let ops = ops.collect::<Result<Vec<_>, ApiError>>()?;
            Ok((!ops.is_empty()).then(|| Edit::from(ops)))
        };
        // The owner has the event also when the store refuses the receipt.
        let moved = self.views.edit_at(self, entry, make).await;
        moved.ok().flatten()
    }
}

/// The Send that `event` tells about.
fn send_id(event: &ViewEvent) -> Option<&str> {
    let id = event.submission_id.as_deref();
    id.filter(|_| event.r#type == ViewEventKind::Submit)
}

fn accepted(view: &LiveView) -> impl Iterator<Item = &Submission> {
    let rows = view.submissions.iter().flatten();
    rows.filter(|row| row.status == SubmissionStatus::Accepted)
}

/// The event of a Send, made again from its receipt.
fn event_of(send: Submission) -> ViewEvent {
    let mut event = ViewEvent::of(ViewEventKind::Submit);
    let values = send.values.into_iter().flatten();
    let values = values.map(|row| (row.node_id, row.value.unwrap_or_default()));
    event.values = Some(values.collect::<Object>());
    event.comments = Some(send.comments.unwrap_or_default());
    event.submission_id = Some(send.id);
    event.node_id = send.node_id;
    event
}

impl Entry {
    /// The Sends that no owner has. One that a callback works on now is not among them.
    pub(super) fn waiting_sends(&self) -> Vec<Submission> {
        let row = self.record.lock();
        let calling = self.feed.calling.lock();
        let waiting = accepted(&row.view).filter(|send| !calling.contains(&send.id));
        waiting.cloned().collect()
    }

    /// Give the new owner the Sends that came while no owner was there.
    pub(super) fn send_again(&self, desk: &Desk, waiting: Vec<Submission>) {
        for send in waiting {
            self.event(desk, event_of(send));
        }
    }

    /// Start to give `event` to a callback of the owner.
    pub(super) fn delivery(&self, desk: &Desk, event: &ViewEvent) -> Option<Delivery> {
        let id = send_id(event)?.to_owned();
        self.feed.calling.lock().insert(id.clone());
        Some(Delivery {
            desk: desk.clone(),
            feed: self.feed.clone(),
            view_id: self.id.clone(),
            id,
        })
    }
}

/// A Send on its way to a callback of the owner. Dropped, the Send waits again.
pub struct Delivery {
    desk: Desk,
    feed: Arc<Feed>,
    view_id: String,
    id: String,
}

impl std::fmt::Debug for Delivery {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut out = out.debug_struct("Delivery");
        out.field("view_id", &self.view_id).field("id", &self.id);
        out.finish_non_exhaustive()
    }
}

impl Delivery {
    /// The callback returned without an error.
    pub async fn done(self) {
        let entry = self.desk.views.entries.lock().get(&self.view_id).cloned();
        if let Some(entry) = entry {
            let ids = std::slice::from_ref(&self.id);
            self.desk.delivered(&entry, ids).await;
        }
    }
}

impl Drop for Delivery {
    fn drop(&mut self) {
        self.feed.calling.lock().remove(&self.id);
    }
}

/// Why the session did not take a Send, within the bound of a receipt.
fn note(error: &ApiError) -> String {
    error.message().chars().take(500).collect()
}

/// Tell the agent about a Send of an app that it opened. Its code does not have to wait for it:
/// the message has the comments and the values, and it waits in the queue of a busy session.
pub(super) fn tell_agent(gw: &Gateway, entry: &Entry, send: &Submission) {
    let row = entry.record.lock();
    let is_agents = matches!(row.owner, Owner::SessionGuest(_));
    let sid = row.view.session_id.as_ref().filter(|_| is_agents);
    let Some(sid) = sid.map(|sid| sid.as_str().to_owned()) else {
        return;
    };
    let message = Box::new(Message {
        request: send_text(&row.view, send),
        idempotency_key: Some(format!("app-send:{}:{}", entry.id, send.id)),
        ..Message::default()
    });
    drop(row);
    let desk = Desk::of(gw);
    let turns = gw.services().turns.clone();
    let (view_id, id) = (entry.id.clone(), send.id.clone());
    gw.ports().spawner.spawn(Box::pin(async move {
        let sent = match desk.store.session_scope(sid).await {
            Ok(Some(session)) => {
                let query = Query::default();
                let (op, turn_id) = (Operation::Submit(message), String::new());
                turns
                    .call(Call {
                        op,
                        session,
                        turn_id,
                        query,
                    })
                    .await
                    .map(drop)
            }
            Ok(None) => return,
            Err(error) => Err(error.into()),
        };
        let entry = desk.views.entries.lock().get(&view_id).cloned();
        if let Some(entry) = entry {
            let (status, note) = match sent {
                Ok(()) => (SubmissionStatus::Delivered, None),
                Err(error) => (SubmissionStatus::Failed, Some(note(&error))),
            };
            desk.moved(&entry, &[id], status, note).await;
        }
    }));
}

/// The events of a view for its owner outside the gateway.
pub(super) struct Reader {
    pub(super) desk: Desk,
    pub(super) entry: EntryRef,
}

impl ViewReader for Reader {
    fn read(&self, after: u64, timeout_ms: u64, public_only: bool) -> ApiFuture<'_, ViewEvents> {
        Box::pin(async move {
            let page = self.desk.read(&self.entry, after, timeout_ms, public_only);
            Ok(page.await)
        })
    }
}
