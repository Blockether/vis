//! Batch transcription and authenticated live voice admission.

use super::{
    common::{answer, path_id, valid_uuid},
    speech,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::{LiveReadiness, remote_engine},
    services::{ApiFuture, LiveStart, VoiceTicket},
    views::Sent,
};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{gateway::DictationStart, routes::match_path};

pub(crate) const MEDIA_PATH: &str = "/v1/sessions/:sid/voice/live/:vid/media";
const MEDIA_PROTOCOL: &str = "vis-voice.v1";

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/voice", speech::submit),
    (Method::Post, "/v1/sessions/:sid/voice", speech::submit),
    (Method::Get, "/v1/voice/model", speech::model),
    (Method::Post, "/v1/voice/model", speech::model),
    (Method::Get, "/v1/voice/jobs/:job-id", speech::job),
    (Method::Delete, "/v1/voice/jobs/:job-id", speech::job),
    (Method::Get, "/v1/voice/jobs/:job-id/events", speech::events),
    (Method::Get, "/v1/voice/live/capabilities", capabilities),
    (Method::Post, "/v1/sessions/:sid/voice/dictation", dictation),
    (Method::Post, "/v1/sessions/:sid/voice/live", start),
    (Method::Get, "/v1/sessions/:sid/voice/live/:vid", session),
    (Method::Delete, "/v1/sessions/:sid/voice/live/:vid", session),
    (Method::Get, MEDIA_PATH, media),
];

fn scopes(req: &Request) -> impl Iterator<Item = &str> {
    req.headers
        .get("sec-websocket-protocol")
        .into_iter()
        .flat_map(|header| header.split(','))
        .map(str::trim)
}

/// The media subprotocol replaces the gateway protocol header only on an upgrade.
pub(crate) fn upgrade(req: &Request) -> Option<Params<'_>> {
    if req.method != "GET"
        || !req
            .headers
            .get("upgrade")
            .is_some_and(|h| h.eq_ignore_ascii_case("websocket"))
        || !req.headers.get("connection").is_some_and(|h| {
            h.split(',')
                .any(|p| p.trim().eq_ignore_ascii_case("upgrade"))
        })
        || !scopes(req).any(|p| p == MEDIA_PROTOCOL)
    {
        return None;
    }
    match_path(MEDIA_PATH, &req.path)
}

pub(crate) fn invalid_ticket() -> ApiError {
    ApiError::new(
        401,
        "invalid-voice-ticket",
        "A valid one-use voice ticket is required",
    )
}

pub(crate) async fn claim(g: &Gateway, req: &Request, p: Params<'_>) -> bool {
    let Some(ticket) = scopes(req).find_map(|p| p.strip_prefix("vis-ticket.")) else {
        return false;
    };
    let Some(host) = g.services().voice_media.as_deref() else {
        return false;
    };
    if ticket.encode_utf16().count() > 80 {
        return false;
    }
    host.claim(VoiceTicket {
        session: p.get("sid").unwrap_or_default().into(),
        voice: p.get("vid").unwrap_or_default().into(),
        origin: req.headers.get("origin").map(str::to_owned),
        ticket: ticket.into(),
    })
    .await
    .unwrap_or(false)
}

async fn readiness(g: &Gateway) -> LiveReadiness {
    match g.services().inference.as_deref() {
        Some(port) => port.live_readiness().await.unwrap_or_default(),
        None => LiveReadiness::default(),
    }
}

fn capabilities<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move { Ok(Response::json(200, &readiness(g).await.capabilities())) })
}

fn dictation<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = speech::check_session(g, &path_id(p, "sid"), true).await?;
        let host = g
            .services()
            .voice_media
            .as_deref()
            .ok_or_else(|| ApiError::new(503, "engine-unavailable", "Local ASR unavailable"))?;
        let data = host
            .start(LiveStart {
                session: session.id,
                body: json!({"dictation":true, "title":session.title}),
                origin: req.headers.get("origin").map(str::to_owned),
                readiness: LiveReadiness::default(),
            })
            .await?;
        let started: DictationStart = serde_json::from_value(data)
            .map_err(|_| ApiError::new(500, "engine-error", "Cannot start the dictation."))?;
        let mut response = answer(201, started)?;
        response.headers.insert("cache-control", "no-store");
        Ok(response)
    })
}

fn start_body(body: Value) -> Result<Value, ApiError> {
    let Value::Object(fields) = body else {
        return Ok(body);
    };
    let mut normalized = serde_json::Map::new();
    for (key, value) in fields {
        // The source converts these typed wire keys to engine keywords first.
        let key = key.replace('-', "_");
        if normalized.insert(key.clone(), value).is_some() {
            return Err(ApiError::new(
                500,
                "engine-error",
                format!("Ambiguous wire key :{}", key.replace('_', "-")),
            ));
        }
    }
    Ok(Value::Object(normalized))
}

/// `auto` or a lowercase language tag with an optional region: `contract/schema/voice.json` start.language.
pub(crate) fn speech_tag(tag: &str) -> bool {
    let lower = |part: &str, len: std::ops::RangeInclusive<usize>| {
        len.contains(&part.len()) && part.bytes().all(|b| b.is_ascii_lowercase())
    };
    match tag.split_once('-') {
        _ if tag == "auto" => true,
        Some((language, region)) => lower(language, 2..=3) && lower(region, 2..=4),
        None => lower(tag, 2..=3),
    }
}

/// The body of a live start. Null is not a value of an optional field.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StartBody {
    schema: f64,
    client_id: String,
    language: String,
    privacy: String,
    #[serde(rename = "muted")]
    _muted: bool,
    #[serde(default)]
    voice_id: Sent<String>,
    #[serde(default)]
    asr_engine: Sent<String>,
    #[serde(default)]
    tts_engine: Sent<String>,
}

impl StartBody {
    fn is_valid(&self) -> bool {
        let is_short = |text: &Sent<String>| {
            let length = text.value().map(|text| text.chars().count());
            text.is_absent() || length.is_some_and(|length| (1..=128).contains(&length))
        };
        let is_remote = |engine: &Sent<String>| engine.value().is_some_and(|e| remote_engine(e));
        let is_private = match self.privacy.as_str() {
            "provider_speech" => true,
            "local_speech" => !is_remote(&self.asr_engine) && !is_remote(&self.tts_engine),
            _ => false,
        };
        is_private
            && self.schema == 1.0
            && valid_uuid(&self.client_id)
            && speech_tag(&self.language)
            && is_short(&self.voice_id)
            && is_short(&self.asr_engine)
            && is_short(&self.tts_engine)
    }
}

fn start<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = speech::check_session(g, &path_id(p, "sid"), true).await?;
        let body = start_body(req.body_json().await?)?;
        let readiness = readiness(g).await;
        let refusal = |status, kind| {
            ApiError::new(status, kind, "Live voice is not available for this request")
        };
        let form = StartBody::deserialize(&body).ok();
        let Some(form) = form.filter(StartBody::is_valid) else {
            return Err(refusal(400, "invalid_request"));
        };
        let Some(host) = g.services().voice_media.as_deref().filter(|_| {
            let asr = form.asr_engine.value().map(String::as_str);
            readiness.admits(asr, form.tts_engine.value().map(String::as_str))
        }) else {
            return Err(refusal(425, "engines_not_ready"));
        };
        let data = host
            .start(LiveStart {
                session: session.id,
                body,
                origin: req.headers.get("origin").map(str::to_owned),
                readiness,
            })
            .await?;
        let mut response = Response::json(201, &data);
        response.headers.insert("cache-control", "no-store");
        Ok(response)
    })
}

fn session<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p.clone(), "sid");
        let missing = || {
            ApiError::new(
                404,
                "voice-not-found",
                "This voice session is no longer available",
            )
        };
        let host = g
            .services()
            .voice_media
            .as_deref()
            .filter(|_| valid_uuid(&sid))
            .ok_or_else(missing)?;
        let id = path_id(p, "vid");
        let sid = sid.to_ascii_lowercase();
        if req.method == "DELETE" {
            if !host.close(sid, id).await? {
                return Err(missing());
            }
            return Ok(Response::json(200, &json!({"closed": true})));
        }
        let snapshot = host.snapshot(sid, id).await?.ok_or_else(missing)?;
        Ok(Response::json(200, &json!(snapshot)))
    })
}

fn media<'a>(_: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !matches!(req.admission, Some(crate::Admission::Voice)) {
            return Err(invalid_ticket());
        }
        let mut response = Response::empty(101);
        response.headers.insert("cache-control", "no-store");
        response
            .headers
            .insert("sec-websocket-protocol", MEDIA_PROTOCOL);
        Ok(response)
    })
}
