use super::common::*;
use crate::{
    ApiError, Body, Gateway, Method, Params, Request, Response, services::ApiFuture,
    turns::Operation,
};
use serde_json::Value;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions/:sid/turns", list),
    (Method::Post, "/v1/sessions/:sid/turns", submit),
    (Method::Get, "/v1/sessions/:sid/turns/:tid", get),
    (Method::Post, "/v1/sessions/:sid/turns/:tid/cancel", cancel),
    (
        Method::Post,
        "/v1/sessions/:sid/cancel-current",
        cancel_current,
    ),
    (Method::Patch, "/v1/sessions/:sid/turns/:tid", edit),
    (Method::Delete, "/v1/sessions/:sid/turns/:tid", delete),
    (Method::Post, "/v1/sessions/:sid/drain-queue", drain),
    (Method::Post, "/v1/sessions/:sid/resume-queue", resume),
    (Method::Post, "/v1/sessions/:sid/queue/send-now", send_now),
];

macro_rules! route {
    ($name:ident,$op:ident) => {
        fn $name<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
            if Operation::$op == Operation::List && !g.services().turns.live_reads() {
                return super::transcripts::list_turns(g, r, p);
            }
            Box::pin(run(g, r, p, Operation::$op))
        }
    };
}
route!(list, List);
route!(submit, Submit);
fn get<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let wait_ms = wait_arg(r, "wait_ms")?;
        if wait_ms.is_some() && r.query_raw("owner_wait_ms").is_some() {
            return Err(invalid("Give wait_ms or owner_wait_ms, not both"));
        }
        let trace = match r.query_raw("include").as_deref() {
            None => false,
            Some("trace") => true,
            _ => return Err(invalid("Unknown turn include section")),
        };
        let mut response = if g.services().turns.live_reads() {
            run(g, r, p.clone(), Operation::Get).await?
        } else {
            super::transcripts::get_turn(g, r, p.clone()).await?
        };
        if trace
            && response.status == 200
            && let Body::Bytes(bytes) = &response.body
        {
            let mut row: Value = serde_json::from_slice(bytes)
                .map_err(|_| ApiError::new(500, "internal-error", "Cannot read turn reply"))?;
            let sid = path_id(p.clone(), "sid");
            let tid = path_id(p, "tid");
            if let Some(object) = row.as_object_mut() {
                object.insert(
                    "trace".into(),
                    super::transcripts::turn_trace(g, r, &sid, &tid).await?,
                );
            }
            response = Response::json(200, &row);
        }
        Ok(response)
    })
}

fn wait_arg(r: &Request, key: &str) -> Result<Option<u64>, ApiError> {
    r.query_raw(key)
        .map(|raw| {
            raw.parse::<u64>()
                .ok()
                .filter(|n| *n <= 30_000)
                .ok_or_else(|| invalid("Wait time must be between 0 and 30000 ms"))
        })
        .transpose()
}
route!(cancel, Cancel);
route!(cancel_current, CancelCurrent);
route!(edit, Edit);
route!(delete, Delete);
route!(drain, Drain);
route!(resume, Resume);
route!(send_now, SendNow);

async fn run(g: &Gateway, r: &Request, p: Params<'_>, op: Operation) -> Result<Response, ApiError> {
    let sid = path_id(p.clone(), "sid");
    let tid = path_id(p, "tid");
    let owner_wait = r
        .query_raw("owner_wait_ms")
        .filter(|_| op == Operation::Get);
    if owner_wait.is_some() && !g.has_named_lease(r) {
        return Err(ApiError::new(
            403,
            "client_extension_owner",
            "A live client lease is required",
        ));
    }
    let mut body = match op {
        Operation::Submit | Operation::Edit => r.body_json().await?,
        Operation::CancelCurrent => r.body_json().await.unwrap_or(Value::Null),
        _ => Value::Null,
    };
    let session = if valid_uuid(&sid) {
        g.services()
            .store
            .session_scope(sid.to_ascii_lowercase())
            .await?
    } else {
        None
    };
    let Some(session) = session else {
        return Err(match op {
            Operation::Get if owner_wait.is_none() => ApiError::turn_not_found(&tid),
            Operation::Cancel | Operation::Edit | Operation::Delete => {
                ApiError::turn_not_found(&tid)
            }
            _ => not_found("session", &sid),
        });
    };
    if op == Operation::Submit && session.session.archived_at.is_some() {
        return Err(
            ApiError::new(409, "session-archived", "session is archived").extra("session_id", sid),
        );
    }
    if op == Operation::Submit {
        if !vis_events::valid_attach_start_input(&body) {
            return Err(invalid("The turn request exceeds a start field limit."));
        }
        crate::skills::expand(g, &session, &mut body).await?;
        g.uploads.resolve(
            &session.session.id,
            g.ports().clock.monotonic_ms(),
            &mut body,
        )?;
    }
    // An edit carries the attachments the row starts with, so it resolves the
    // staged uploads a submit does.
    if op == Operation::Edit && body.get("attachments").is_some() {
        if !vis_events::valid_attach_start_input(&body) {
            return Err(invalid("The turn request exceeds a start field limit."));
        }
        g.uploads.resolve(
            &session.session.id,
            g.ports().clock.monotonic_ms(),
            &mut body,
        )?;
    }
    let query = crate::turns::Query {
        automation: false,
        queued_only: r.query_str("status").as_deref() == Some("queued"),
        owner_wait_ms: if op == Operation::Get {
            wait_arg(r, "owner_wait_ms")?
        } else {
            None
        },
        wait_ms: if op == Operation::Get {
            wait_arg(r, "wait_ms")?
        } else {
            None
        },
    };
    g.services()
        .turns
        .call(crate::turns::Call {
            op,
            session,
            turn_id: tid,
            body,
            query,
        })
        .await
}
