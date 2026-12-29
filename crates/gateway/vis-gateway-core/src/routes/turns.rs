use super::common::*;
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    prompt::command_request,
    services::ApiFuture,
    store::SessionFacts,
    turns::{Call, Operation, Query, QueueEdit, Submission},
    views::{Exact, Sent},
};
use serde::Deserialize;
use serde_json::Value;
use std::borrow::Cow;
use vis_contract::{
    foreign,
    sessions::{GoalControl, SessionGoals},
};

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
    (Method::Get, "/v1/sessions/:sid/goals", goals),
    (Method::Post, "/v1/sessions/:sid/goal", control_goal),
];

async fn session_id(g: &Gateway, p: Params<'_>) -> Result<String, ApiError> {
    let id = path_id(p, Param::Sid);
    let session = super::sessions::lookup(g, &id).await?;
    Ok(session.ok_or_else(|| not_found("session", &id))?.session.id)
}

fn goals<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let goals = g.services().turns.goals(session_id(g, p).await?).await?;
        answer(200, SessionGoals { goals })
    })
}

fn control_goal<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let (sid, body) = (session_id(g, p).await?, r.body_json().await?);
        let invalid = |_| ApiError::new(400, "invalid-request", "action must be pause or clear");
        let Exact(GoalControl { action }) = serde_json::from_value(body).map_err(invalid)?;
        let goal = g.services().turns.control_goal(sid, action).await?;
        answer(200, goal)
    })
}

macro_rules! route {
    ($name:ident,$op:ident) => {
        fn $name<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
            Box::pin(run(g, r, p, Operation::$op))
        }
    };
}
route!(cancel, Cancel);
route!(delete, Delete);
route!(drain, Drain);
route!(resume, Resume);
route!(send_now, SendNow);

fn list<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    // The list of all turns has no pages.
    if r.member().is_some() && r.query_raw(QueryKey::Status).as_deref() != Some("queued") {
        return Box::pin(async { Err(crate::member_closed()) });
    }
    if !g.services().turns.live_reads() {
        return super::transcripts::list_turns(g, r, p);
    }
    Box::pin(run(g, r, p, Operation::List))
}

fn get<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let wait_ms = wait_arg(r, QueryKey::WaitMs)?;
        let owner_wait = r.query_raw(QueryKey::OwnerWaitMs).is_some();
        if wait_ms.is_some() && owner_wait {
            return Err(invalid("Give wait_ms or owner_wait_ms, not both"));
        }
        if !g.services().turns.live_reads() {
            return super::transcripts::get_turn(g, r, p).await;
        }
        if owner_wait && r.member().is_some() {
            return Err(crate::member_closed());
        }
        if owner_wait && !g.has_named_lease(r) {
            return Err(ApiError::new(
                403,
                "client_extension_owner",
                "A live client lease is required",
            ));
        }
        run(g, r, p, Operation::Get).await
    })
}

fn wait_arg(r: &Request, key: QueryKey) -> Result<Option<u64>, ApiError> {
    r.query_raw(key)
        .map(|raw| {
            raw.parse::<u64>()
                .ok()
                .filter(|n| *n <= 30_000)
                .ok_or_else(|| invalid("Wait time must be between 0 and 30000 ms"))
        })
        .transpose()
}

/// The fields of a message that a member can send. The project of the member
/// decides the model, and a command could reach more than the agent.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MemberMessage<'a> {
    #[serde(borrow, default, deserialize_with = "foreign::word")]
    request: Option<Cow<'a, str>>,
    #[serde(borrow, default, deserialize_with = "foreign::word")]
    display_request: Option<Cow<'a, str>>,
    #[serde(borrow, default, deserialize_with = "foreign::word")]
    idempotency_key: Option<Cow<'a, str>>,
    #[serde(default)]
    attachments: Sent<Vec<MemberUpload>>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MemberUpload {
    upload_id: String,
}

/// The longest text of one message of a member, in bytes.
const MEMBER_TEXT: usize = 256 * 1024;

fn check_member_message(body: &Value) -> Result<(), ApiError> {
    if !body.is_object() {
        return Ok(());
    }
    let message = MemberMessage::deserialize(body).map_err(|_| crate::member_closed())?;
    let is_id = |file: &MemberUpload| (1..=128).contains(&file.upload_id.len());
    let files = message.attachments.value();
    let has_ids = files.is_some_and(|files| !files.is_empty() && files.iter().all(is_id));
    if !message.attachments.is_absent() && !has_ids {
        return Err(crate::member_closed());
    }
    // Each parser of commands skips other leading characters.
    let skipped = |c: char| {
        c.is_whitespace() || c.is_control() || crate::prompt::blank(c.encode_utf8(&mut [0; 4]))
    };
    let request = message.request.as_deref().unwrap_or_default();
    if request.trim_start_matches(skipped).starts_with(['/', '!']) {
        return Err(crate::member_closed());
    }
    let texts = [
        message.request,
        message.display_request,
        message.idempotency_key,
    ];
    if texts.iter().flatten().any(|text| text.len() > MEMBER_TEXT) {
        return Err(ApiError::new(
            413,
            "member/message-too-long",
            "The message is too long.",
        ));
    }
    Ok(())
}

/// The session of a request, or `missing` when there is none.
async fn session(
    g: &Gateway,
    sid: &str,
    missing: impl FnOnce() -> ApiError + Send,
) -> Result<SessionFacts, ApiError> {
    if !valid_uuid(sid) {
        return Err(missing());
    }
    let store = &g.services().store;
    let session = store.session_get(sid.to_ascii_lowercase()).await?;
    session.ok_or_else(missing)
}

// Queued commands do not carry the device's live folder approval.
fn check_cd(r: &Request, body: &Value) -> Result<(), ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Asked<'a> {
        #[serde(borrow, deserialize_with = "foreign::text")]
        request: Cow<'a, str>,
    }
    if r.is_remote_host()
        && let Asked { request } = foreign::view(body)
        && let Some((crate::turns::slashes::Command::Cd, path)) =
            crate::turns::slashes::parse(&request)
        && !path.is_empty()
    {
        return Err(ApiError::new(
            403,
            "host/folders-closed",
            "Use the project picker to change folders.",
        ));
    }
    Ok(())
}

fn submit<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
        let body = r.body_json().await?;
        if r.member().is_some() {
            check_member_message(&body)?;
        }
        check_cd(r, &body)?;
        let session = session(g, &sid, || not_found("session", &sid)).await?;
        if session.session.archived_at.is_some() {
            let error = ApiError::new(409, "session-archived", "session is archived");
            return Err(error.extra("session_id", sid));
        }
        check_start_limits(&body)?;
        let mut message = Submission::read(body)?;
        crate::skills::expand(g, &session, &mut message).await?;
        g.staging(r).resolve(
            &session.session.id,
            g.ports().clock.monotonic_ms(),
            &mut message.attachments,
        )?;
        let mut refs = std::mem::take(&mut message.comments);
        if command_request(&message.request) {
            // A comment is no argument of a command. The drafts stay in their app.
            refs.clear();
        }
        let sid = &session.session.id;
        let comments = g.views().comments(g, sid, &refs).await?;
        if let Some(comments) = &comments {
            message.add_comments(&comments.text);
        }
        let op = Operation::Submit(Box::new(message));
        let response = call(g, r, session, String::new(), op).await?;
        // The turn has the comments, so the app shows them as sent.
        if let Some(comments) = comments {
            g.views().clear_comments(g, comments).await;
        }
        Ok(response)
    })
}

/// An edit carries the attachments the row starts with, so it resolves the staged uploads
/// a submit does.
fn edit<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let (sid, tid) = (path_id(p, Param::Sid), path_id(p, Param::Tid));
        let body = r.body_json().await?;
        check_cd(r, &body)?;
        let session = session(g, &sid, || ApiError::turn_not_found(&tid)).await?;
        check_start_limits(&body)?;
        let mut edit =
            QueueEdit::read(body).map_err(|error| error.extra("turn_id", tid.as_str()))?;
        if let Some(files) = &mut edit.attachments {
            let now = g.ports().clock.monotonic_ms();
            g.uploads.resolve(&session.session.id, now, files)?;
        }
        call(g, r, session, tid, Operation::Edit(Box::new(edit))).await
    })
}

fn check_start_limits(body: &Value) -> Result<(), ApiError> {
    if vis_events::valid_attach_start_input(body) {
        Ok(())
    } else {
        Err(invalid("The turn request exceeds a start field limit."))
    }
}

fn cancel_current<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Body<'a> {
        #[serde(borrow, deserialize_with = "foreign::text")]
        idempotency_key: Cow<'a, str>,
    }
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
        let body = r.body_json().await?;
        let session = session(g, &sid, || not_found("session", &sid)).await?;
        let Body { idempotency_key } = foreign::view(&body);
        let op = Operation::CancelCurrent(idempotency_key.into_owned());
        call(g, r, session, String::new(), op).await
    })
}

async fn run(g: &Gateway, r: &Request, p: Params<'_>, op: Operation) -> Result<Response, ApiError> {
    let (sid, tid) = (path_id(p, Param::Sid), path_id(p, Param::Tid));
    let names_turn = match op {
        Operation::Get => r.query_raw(QueryKey::OwnerWaitMs).is_none(),
        Operation::Cancel | Operation::Delete => true,
        _ => false,
    };
    let session = session(g, &sid, || {
        if names_turn {
            ApiError::turn_not_found(&tid)
        } else {
            not_found("session", &sid)
        }
    })
    .await?;
    call(g, r, session, tid, op).await
}

async fn call(
    g: &Gateway,
    r: &Request,
    session: SessionFacts,
    turn_id: String,
    op: Operation,
) -> Result<Response, ApiError> {
    let is_get = op == Operation::Get;
    let wait = |key| if is_get { wait_arg(r, key) } else { Ok(None) };
    let query = Query {
        queued_only: r.query_str(QueryKey::Status).as_deref() == Some("queued"),
        owner_wait_ms: wait(QueryKey::OwnerWaitMs)?,
        wait_ms: wait(QueryKey::WaitMs)?,
        ..Query::for_request(r)
    };
    let call = Call {
        op,
        session,
        turn_id,
        query,
    };
    g.services().turns.call(call).await
}
