//! The native session app port has no SDK lease, global scope or callbacks.

use super::*;

/// What a session worker does with its app.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Operation {
    view_id: Sent<String>,
    operation: Sent<String>,
    options: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Options {
    after: Sent<u64>,
    after_seq: Sent<u64>,
    public_only: Sent<bool>,
    nodes: Sent<Vec<Value>>,
    patch: Sent<Value>,
    ending: Value,
}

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
        args: Value,
        waiting: &(dyn Fn(bool) + Sync),
        recheck: &(dyn Fn() -> Result<(), ApiError> + Sync),
    ) -> Result<ViewAnswer, ApiError> {
        let invalid = || invalid_patch("Invalid session app operation.");
        let args: Operation = fields(args);
        let id = args.view_id.text().ok_or_else(invalid)?;
        let entry = self.load_guest_app(gw, sid, generation_owner, id).await?;
        // Loading a stored view can outlive the worker's eval scope.
        recheck()?;
        let options: Options = fields(args.options);
        let after = options.after.value().copied().unwrap_or_default();
        match args.operation.value().map(String::as_str) {
            Some("events") if options.public_only.value().copied().unwrap_or(true) => {
                let mut page = Desk::of(gw).read(&entry, after, 0, true).await;
                page.view_id = Some(id.to_owned());
                return Ok(ViewAnswer::Events(page.into()));
            }
            Some("watch") => {
                let after_seq = options.after_seq.into_value().unwrap_or_default();
                let since = ViewWatch { after, after_seq };
                let input = gw.services().turns.wait_for_input(sid, activation);
                wait_app(&entry, &*gw.ports().clock, &since, waiting, input).await;
                recheck()?;
            }
            Some("patch") => {
                let body = if options.patch.is_absent() && !options.nodes.is_absent() {
                    PatchBody::nodes(options.nodes)
                } else if options.nodes.is_absent() && !options.patch.is_absent() {
                    fields(options.patch.into_value().unwrap_or_default())
                } else {
                    return Err(invalid());
                };
                self.patch(gw, &entry, Patch::read(body)?).await?;
            }
            Some("close") => {
                let ending = Ending::read(options.ending)?;
                let closed = self.close(gw, &entry, ending, false).await?;
                let state = ViewState {
                    result: closed.result,
                    ..entry.state()
                };
                return Ok(ViewAnswer::State(state.into()));
            }
            _ => return Err(invalid()),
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
