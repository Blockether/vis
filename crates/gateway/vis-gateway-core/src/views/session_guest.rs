//! The native session app port has no SDK lease, global scope or callbacks.

use super::*;
use vis_contract::{open::Object, services::AppOperation};

impl ViewRegistry {
    pub async fn guest_app_open(
        &self,
        gw: &Gateway,
        sid: &str,
        generation_owner: &str,
        view: Value,
    ) -> Result<ViewOpened, ApiError> {
        let opening = Opening::read(view).filter(|opening| {
            opening.is_app() && !opening.is_global() && opening.is_for(Some(sid))
        });
        let mut opening =
            opening.ok_or_else(|| invalid_view("Open a session app in the calling session."))?;
        opening.validators = Sent::Absent;
        self.open_live(gw, Some(sid), guest_owner(generation_owner), opening)
            .await
    }

    pub async fn guest_app_operation(
        &self,
        gw: &Gateway,
        (sid, activation): (&str, &str),
        generation_owner: &str,
        call: AppOperation,
        waiting: &(dyn Fn(bool) + Sync),
        recheck: &(dyn Fn() -> Result<(), ApiError> + Sync),
    ) -> Result<ViewAnswer, ApiError> {
        let id = call.view_id();
        let entry = self.load_guest_app(gw, sid, generation_owner, id).await?;
        // Loading a stored view can outlive the worker's eval scope.
        recheck()?;
        match call {
            AppOperation::Events(call) => {
                let after = call.options.and_then(|options| options.after);
                let after = after.unwrap_or_default();
                let mut page = Desk::of(gw).read(&entry, after, 0, true).await;
                page.view_id = Some(call.view_id);
                return Ok(ViewAnswer::Events(page.into()));
            }
            AppOperation::Watch(call) => {
                let options = call.options.unwrap_or_default();
                let since = ViewWatch {
                    after: options.after.unwrap_or_default(),
                    after_seq: options.after_seq.unwrap_or_default(),
                };
                let input = gw.services().turns.wait_for_input(sid, activation);
                wait_app(&entry, &*gw.ports().clock, &since, waiting, input).await;
                recheck()?;
            }
            AppOperation::Patch(call) => {
                let rows = |rows: Vec<Object>| {
                    let rows: Vec<Value> = rows.into_iter().map(Value::Object).collect();
                    rows.into()
                };
                let body = match (call.options.patch, call.options.nodes) {
                    (None, Some(nodes)) => PatchBody::nodes(rows(nodes)),
                    (Some(patch), None) => PatchBody::ops(rows(patch.ops)),
                    (Some(_), Some(_)) | (None, None) => {
                        return Err(invalid_patch("Give nodes or a patch."));
                    }
                };
                self.patch(gw, &entry, Patch::read(body)?).await?;
            }
            AppOperation::Close(call) => {
                let ending = call.options.and_then(|options| options.ending);
                let ending = Ending::read(ending.map_or(Value::Null, Value::Object))?;
                let closed = self.close(gw, &entry, ending, false).await?;
                let state = ViewState {
                    result: closed.result,
                    ..entry.state()
                };
                return Ok(ViewAnswer::State(state.into()));
            }
        }
        Ok(ViewAnswer::State(entry.state().into()))
    }

    async fn load_guest_app(
        &self,
        gw: &Gateway,
        sid: &str,
        generation_owner: &str,
        id: &str,
    ) -> Result<EntryRef, ApiError> {
        self.load(gw, Some(sid), id)
            .await?
            .filter(|entry| entry.is_app() && entry.is_owned(&guest_owner(generation_owner)))
            .ok_or_else(|| {
                ApiError::new(
                    404,
                    "view-not-found",
                    "This session worker does not own the app.",
                )
            })
    }
}

fn guest_owner(owner: &str) -> Owner {
    Owner::SessionGuest(owner.into())
}

async fn wait_app(
    entry: &Entry,
    clock: &dyn Clock,
    since: &ViewWatch,
    waiting: &(dyn Fn(bool) + Sync),
    mut input: crate::ports::BoxFuture<'_, ()>,
) {
    let start = clock.monotonic_ms();
    loop {
        let serial = entry.feed.signal.serial();
        if readiness(entry, since).is_some() {
            break;
        }
        let remaining = 30_000u64.saturating_sub(clock.monotonic_ms().saturating_sub(start));
        if remaining == 0 {
            break;
        }
        waiting(true);
        let mut change = std::pin::pin!(entry.feed.signal.wait(serial, clock, remaining));
        let steered = poll_fn(|cx| {
            if input.as_mut().poll(cx).is_ready() {
                Poll::Ready(true)
            } else {
                change.as_mut().poll(cx).map(|()| false)
            }
        })
        .await;
        if steered {
            break;
        }
    }
    waiting(false);
}
