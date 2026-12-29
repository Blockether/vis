use super::*;
use crate::views::Sent;
use std::collections::HashSet;
use vis_contract::sessions::{AttachAnswer, AttachSelector};
use vis_events::{
    ATTACH_CONTROL_BODY_BYTES, ATTACH_MAX_SESSIONS, ATTACH_MAX_WIRE_INTEGER, AttachError,
    AttachRequest,
};

/// The open streams that one member can hold.
const MEMBER_STREAMS: usize = 32;

pub(super) fn open<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        if request.is_owned_stdio() {
            return Err(host_refusal());
        }
        let owner = request.attach_owner()?;
        let fleet = fleet_param(request)?;
        if fleet && matches!(owner, Some(vis_events::AttachOwner::Bound { .. })) {
            return Err(crate::unauthorized());
        }
        // The fleet shows the sessions of the owner. The Companion always asks for it.
        let fleet = fleet && request.member().is_none();
        if let Some(member) = owner.as_ref().filter(|_| request.member().is_some())
            && gw.events().streams_of(member) >= MEMBER_STREAMS
        {
            return Err(ApiError::new(
                429,
                "member/stream-limit",
                "Too many open streams. Close one first.",
            ));
        }
        let key = stream_key(gw)?;
        let epoch = gw.ports().random.uuid().ok_or_else(random_error)?;
        let clock = Arc::new(EventClock(gw.ports().clock.clone()));
        if let Some(vis_events::AttachOwner::Lease(id)) = &owner
            && !gw.leases.lock().contains(id)
        {
            return Ok(Response::sse(Body::Empty));
        }
        let attachment = gw
            .events()
            .open_attach(key, epoch.into(), owner, fleet, clock.wall_ms())
            .ok_or_else(random_error)?;
        let producers = gw.services().events.sources();
        let registry = gw.views().clone();
        let mut stream = Sse::attach(attachment, clock).with_options(
            StreamOptions {
                elide_app_patches: request.query_str("app_patches").as_deref() == Some("elided"),
                summarize_app_opens: request.query_str("app_opens").as_deref() == Some("summary"),
            },
            Arc::new(move |sid, id| {
                registry.is_app(sid, id) || producers.as_ref().is_some_and(|p| p.is_app(sid, id))
            }),
        );
        let gzip = accepts_gzip(request);
        if ["cf-ray", "cf-connecting-ip", "x-forwarded-for", "via"]
            .iter()
            .any(|name| request.headers.get(name).is_some())
        {
            stream = stream.with_initial(proxy_pad(gzip));
        }
        Ok(sse_response(Box::pin(stream), gzip))
    })
}

/// A random stream key in URL-safe Base64 without padding.
fn stream_key(gw: &Gateway) -> Result<String, ApiError> {
    let mut secret = [0; 16];
    if !gw.ports().random.fill(&mut secret) {
        return Err(random_error());
    }
    Ok(vis_contract::base64::base64_encode(&secret)
        .trim_end_matches('=')
        .replace('+', "-")
        .replace('/', "_"))
}

fn fleet_param(request: &Request) -> Result<bool, ApiError> {
    match request.query_str("fleet").as_deref() {
        None | Some("false") => Ok(false),
        Some("true") => Ok(true),
        Some(_) => Err(ApiError::new(
            400,
            "bad-request",
            "The fleet parameter must be true or false.",
        )),
    }
}

/// Publish the held notices of a new attachment and load its detail in the background.
async fn announce(gw: &Gateway, detail: vis_events::AttachGeneration) {
    let events = &gw.services().events;
    for notice in gw.events().take_notices(detail.sid()) {
        let _ = events
            .publish_view(
                Some(detail.sid()),
                gw.ports().clock.wall_ms(),
                Payload::Notification(notice),
                false,
            )
            .await;
    }
    let events = events.clone();
    gw.ports().spawner.spawn(Box::pin(async move {
        if detail.current() && events.load_attach_detail(detail.sid()).await.is_ok() {
            detail.emit(events.hub());
        }
    }));
}

/// The sessions of `attach` that belong to somebody else. They look like missing ones.
async fn foreign_sessions(
    gw: &Gateway,
    request: &Request,
    attach: &[AttachRequest],
    detach: &[String],
) -> Result<HashSet<String>, ApiError> {
    let mut foreign = HashSet::new();
    let Some(owner) = request.member() else {
        for sid in attach.iter().map(|row| &row.session_id).chain(detach) {
            request.require_session(sid)?;
        }
        return Ok(foreign);
    };
    // Each session costs a read. A detach touches only this stream.
    if attach.len() > ATTACH_MAX_SESSIONS {
        return Err(attach_error(AttachError::TooMany));
    }
    for row in attach {
        let (store, sid) = (&gw.services().store, &row.session_id);
        if !store.session_is_owned(sid.clone(), owner.into()).await? {
            foreign.insert(sid.clone());
        }
    }
    Ok(foreign)
}

pub(super) fn control<'a>(
    gw: &'a Gateway,
    request: &'a Request,
    params: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        if request.is_owned_stdio() {
            return Err(host_refusal());
        }
        let hub = gw.events();
        let handle = hub
            .attach_handle(
                params.get("stream_id").unwrap_or_default(),
                request.attach_owner()?.as_ref(),
            )
            // Reject before reading the body. Do not promise to reuse this socket.
            .ok_or_else(|| closed().closing())?;
        let (attach, detach) = control_body(request).await?;
        // Authorize the whole batch before beginning any change to the stream.
        let foreign = foreign_sessions(gw, request, &attach, &detach).await?;
        let permit = handle.control().await.map_err(attach_error)?;
        let detached = permit.begin(&attach, &detach).map_err(attach_error)?;
        let mut attached = Vec::new();
        let mut missing = Vec::new();
        let events = &gw.services().events;
        for entry in attach {
            let (sid, id) = (entry.session_id.clone(), entry.attach_id);
            let retry = permit.prepare(&entry).map_err(attach_error)?;
            // It keeps the session loaded until the stream watches it.
            let mut loaded = None;
            // A session of another owner looks like a missing one.
            let exists = if foreign.contains(&sid) || hub.attach_fenced(&sid) {
                false
            } else if retry {
                events.session_exists(&sid).await?
            } else {
                loaded = events.load_attach(&sid).await?;
                loaded.is_some()
            };
            let registered = permit.register(hub, entry, exists, retry);
            drop(loaded);
            if !registered.map_err(attach_error)? {
                missing.push(sid);
                continue;
            }
            attached.push(AttachSelector {
                session_id: sid.as_str().into(),
                attach_id: id,
            });
            if !retry {
                announce(gw, permit.generation(sid, id)).await;
            }
        }
        if !permit.is_open() {
            return Err(closed());
        }
        answer(
            200,
            AttachAnswer {
                attached,
                detached,
                missing,
            },
        )
    })
}

/// A session to attach. `after` and `epoch` resume an earlier stream.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct AttachRow {
    session_id: Value,
    attach_id: Value,
    #[serde(default)]
    after: Sent<Value>,
    #[serde(default)]
    epoch: Sent<String>,
}

/// One attach row. Each session occurs once in the request.
fn parse_attach_row(row: &Value, seen: &mut HashSet<String>) -> Option<AttachRequest> {
    let row = AttachRow::deserialize(row.as_object()?).ok()?;
    let sid = parse_sid(&row.session_id)?;
    if !seen.insert(sid.clone()) {
        return None;
    }
    let attach_id = wire_integer(&row.attach_id).filter(|n| *n > 0)?;
    let resume = match (row.after, row.epoch) {
        (Sent::Absent, Sent::Absent) => None,
        (Sent::Value(after), Sent::Value(epoch)) if !epoch.is_empty() => {
            Some((wire_integer(&after)?, epoch))
        }
        _ => return None,
    };
    Some(AttachRequest {
        session_id: sid,
        attach_id,
        resume,
    })
}

async fn control_body(request: &Request) -> Result<(Vec<AttachRequest>, Vec<String>), ApiError> {
    let body = request
        .body_prefix(ATTACH_CONTROL_BODY_BYTES + 1)
        .await
        .map_err(|refusal| {
            if refusal.status == 401 {
                refusal
            } else {
                bad_body()
            }
        })?;
    if body.len() > ATTACH_CONTROL_BODY_BYTES {
        return Err(ApiError::new(
            413,
            "payload-too-large",
            "The attachment request exceeds the control body limit.",
        ));
    }
    serde_json::from_slice::<Value>(&body)
        .ok()
        .and_then(|body| parse_body(&body))
        .ok_or_else(bad_body)
}

fn parse_body(body: &Value) -> Option<(Vec<AttachRequest>, Vec<String>)> {
    let mut attach = Vec::new();
    let mut detach = Vec::new();
    let mut seen = HashSet::new();
    for (key, list) in body.as_object()? {
        let rows = list.as_array()?;
        match key.as_str() {
            "attach" => {
                for row in rows {
                    attach.push(parse_attach_row(row, &mut seen)?);
                }
            }
            "detach" => {
                for row in rows {
                    detach.push(parse_sid(row)?);
                }
            }
            _ => return None,
        }
    }
    if detach.iter().any(|sid| seen.contains(sid)) {
        return None;
    }
    seen.clear();
    detach.retain(|sid| seen.insert(sid.clone()));
    Some((attach, detach))
}

fn wire_integer(value: &Value) -> Option<u64> {
    if let Some(integer) = value.as_u64() {
        return (integer <= ATTACH_MAX_WIRE_INTEGER).then_some(integer);
    }
    let number = value.as_f64()?;
    if number < 0.0 || number.fract() != 0.0 {
        return None;
    }
    number
        .abs()
        .to_string()
        .parse::<u64>()
        .ok()
        .filter(|integer| *integer <= ATTACH_MAX_WIRE_INTEGER)
}

fn parse_sid(value: &Value) -> Option<String> {
    let raw = value.as_str()?;
    crate::routes::common::valid_uuid(raw).then(|| raw.to_ascii_lowercase())
}

fn host_refusal() -> ApiError {
    ApiError::new(403, "permission-denied", "A host cannot attach sessions.")
}
fn random_error() -> ApiError {
    ApiError::new(
        500,
        "internal-error",
        "The attachment stream cannot be created.",
    )
}
fn bad_body() -> ApiError {
    ApiError::new(400, "bad-request", "The attachment request is not valid.")
}
fn closed() -> ApiError {
    ApiError::new(404, "not-found", "The stream is closed or unknown.")
}
fn attach_error(error: AttachError) -> ApiError {
    match error {
        AttachError::Closed => closed(),
        AttachError::OldId => ApiError::new(
            400,
            "bad-request",
            "An attach id must be larger than the previous id.",
        ),
        AttachError::TooMany => ApiError::new(409, "conflict", "The stream has too many sessions."),
    }
}
