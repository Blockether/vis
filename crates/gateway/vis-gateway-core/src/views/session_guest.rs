//! The native session app port has no SDK lease, global scope or callbacks.

use super::*;

impl ViewRegistry {
    pub async fn guest_app_open(
        &self,
        gw: &Gateway,
        sid: &str,
        generation_owner: &str,
        mut view: Value,
    ) -> Result<Value, ApiError> {
        if view.get("placement").and_then(Value::as_str) != Some("attachment")
            || view.get("scope").and_then(Value::as_str) == Some("global")
            || view.get("session_id").is_some_and(|id| id != sid)
        {
            return Err(invalid_view("Open a session app in the calling session."));
        }
        if let Some(fields) = view.as_object_mut() {
            fields.remove("session_id");
        }
        self.open_live(
            gw,
            Some(sid),
            guest_owner(generation_owner),
            view,
            &Value::Null,
        )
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
    ) -> Result<Value, ApiError> {
        let invalid = || invalid_patch("Invalid session app operation.");
        let id = args.get("view_id").and_then(nonblank).ok_or_else(invalid)?;
        let entry = self.load_guest_app(gw, sid, generation_owner, id).await?;
        // Loading a stored view can outlive the worker's eval scope.
        recheck()?;
        let opts = args.get("options").unwrap_or(&Value::Null);
        let after = opts
            .get("after")
            .and_then(Value::as_u64)
            .unwrap_or_default();
        match args.get("operation").and_then(Value::as_str) {
            Some("events")
                if opts
                    .get("public_only")
                    .and_then(Value::as_bool)
                    .unwrap_or(true) =>
            {
                let mut page = entry.page(after, 0, true, &*gw.ports().clock).await;
                if let Some(fields) = page.as_object_mut() {
                    fields.insert("view_id".into(), id.into());
                }
                Ok(page)
            }
            Some("watch") => {
                let seq = opts
                    .get("after_seq")
                    .and_then(Value::as_u64)
                    .unwrap_or_default();
                let input = gw.services().turns.wait_for_input(sid, activation);
                wait_app(&entry, &*gw.ports().clock, after, seq, waiting, input).await;
                recheck()?;
                Ok(entry.state())
            }
            Some("patch") => {
                let patch = match (opts.get("nodes"), opts.get("patch")) {
                    (Some(nodes), None) => json!({"nodes":nodes}),
                    (None, Some(patch)) => patch.clone(),
                    _ => return Err(invalid()),
                };
                self.patch(gw, &entry, patch).await?;
                Ok(entry.state())
            }
            Some("close") => {
                self.close(
                    gw,
                    &entry,
                    opts.get("ending").unwrap_or(&Value::Null),
                    false,
                )
                .await?;
                Ok(entry.state())
            }
            _ => Err(invalid()),
        }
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
    after: u64,
    seq: u64,
    waiting: &(dyn Fn(bool) + Sync),
    mut input: crate::ports::BoxFuture<'_, ()>,
) {
    let start = clock.monotonic_ms();
    loop {
        let serial = entry.feed.signal.serial();
        if readiness(entry, after, seq).is_some() {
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
