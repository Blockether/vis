//! Batch transcription and authenticated live voice admission.

use super::{
    common::{answer, path_id, valid_uuid},
    speech,
};
use crate::{
    ApiError, Gateway, Header, Method, Param, Params, Request, Response,
    ports::{LiveReadiness, remote_engine},
    services::{ApiFuture, LiveKind, LiveStart, LiveTalk, VoiceTicket},
    views::Sent,
};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    routes::match_path,
    voice::{DictationStart, VoiceLiveClosed},
};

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
        .get(Header::WebSocketProtocol)
        .into_iter()
        .flat_map(|header| header.split(','))
        .map(str::trim)
}

/// The media subprotocol replaces the gateway protocol header only on an upgrade.
pub(crate) fn upgrade(req: &Request) -> Option<Params<'_>> {
    if req.method != "GET"
        || !req
            .headers
            .get(Header::Upgrade)
            .is_some_and(|h| h.eq_ignore_ascii_case("websocket"))
        || !req.headers.get(Header::Connection).is_some_and(|h| {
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
        session: p.get(Param::Sid).unwrap_or_default().into(),
        voice: p.get(Param::Vid).unwrap_or_default().into(),
        origin: req.headers.get(Header::Origin).map(str::to_owned),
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
    Box::pin(async move { answer(200, readiness(g).await.capabilities()) })
}

fn dictation<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = speech::check_session(g, &path_id(p, Param::Sid), true).await?;
        let host = g
            .services()
            .voice_media
            .as_deref()
            .ok_or_else(|| ApiError::new(503, "engine-unavailable", "Local ASR unavailable"))?;
        let started = host
            .start(LiveStart {
                session: session.id,
                kind: LiveKind::Dictation {
                    title: session.title,
                },
                origin: req.headers.get(Header::Origin).map(str::to_owned),
                readiness: LiveReadiness::default(),
            })
            .await?;
        let started = DictationStart {
            media_path: started.media_path,
            ticket: started.ticket,
        };
        let mut response = answer(201, started)?;
        response.headers.insert(Header::CacheControl, "no-store");
        Ok(response)
    })
}

/// The fields of a start. `None` for a body that is not one.
fn start_body(body: Value) -> Result<Option<StartBody>, ApiError> {
    let Value::Object(fields) = body else {
        return Ok(None);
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
    let form = StartBody::deserialize(Value::Object(normalized)).ok();
    Ok(form.filter(StartBody::is_valid))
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
    muted: bool,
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
        let session = speech::check_session(g, &path_id(p, Param::Sid), true).await?;
        let form = start_body(req.body_json().await?)?;
        let readiness = readiness(g).await;
        let refusal = |status, kind| {
            ApiError::new(status, kind, "Live voice is not available for this request")
        };
        let Some(form) = form else {
            return Err(refusal(400, "invalid_request"));
        };
        let Some(host) = g.services().voice_media.as_deref().filter(|_| {
            let asr = form.asr_engine.value().map(String::as_str);
            readiness.admits(asr, form.tts_engine.value().map(String::as_str))
        }) else {
            return Err(refusal(425, "engines_not_ready"));
        };
        let started = host
            .start(LiveStart {
                session: session.id,
                kind: LiveKind::Talk(LiveTalk {
                    client_id: form.client_id,
                    language: form.language,
                    is_muted: form.muted,
                    asr_engine: form.asr_engine.into_value(),
                    tts_engine: form.tts_engine.into_value(),
                }),
                origin: req.headers.get(Header::Origin).map(str::to_owned),
                readiness,
            })
            .await?;
        let mut response = answer(201, started)?;
        response.headers.insert(Header::CacheControl, "no-store");
        Ok(response)
    })
}

fn session<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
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
        let id = path_id(p, Param::Vid);
        let sid = sid.to_ascii_lowercase();
        if req.method == "DELETE" {
            if !host.close(sid, id).await? {
                return Err(missing());
            }
            return answer(200, VoiceLiveClosed { closed: true });
        }
        let snapshot = host.snapshot(sid, id).await?.ok_or_else(missing)?;
        Ok(Response::json(200, &snapshot))
    })
}

fn media<'a>(_: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !matches!(req.admission, Some(crate::Admission::Voice)) {
            return Err(invalid_ticket());
        }
        let mut response = Response::empty(101);
        response.headers.insert(Header::CacheControl, "no-store");
        response
            .headers
            .insert(Header::WebSocketProtocol, MEDIA_PROTOCOL);
        Ok(response)
    })
}
