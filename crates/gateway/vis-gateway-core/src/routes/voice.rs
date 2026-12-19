//! Batch transcription and authenticated live voice admission.

use super::{
    common::{path_id, valid_uuid},
    speech,
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::{LiveReadiness, remote_engine},
    services::{ApiFuture, LiveStart, VoiceTicket},
};
use serde_json::{Value, json};
use vis_contract::routes::match_path;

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
        let invalid = || {
            ApiError::new(
                400,
                "invalid-audio",
                "Expected a stream UUID, sample offset and up to two seconds of mono PCM16",
            )
        };
        let id = req
            .query_str("stream_id")
            .filter(|id| valid_uuid(id))
            .ok_or_else(invalid)?;
        let offset = req
            .query_str("sample_offset")
            .and_then(|s| s.parse::<usize>().ok())
            .ok_or_else(invalid)?;
        let bytes = req.body_bytes().await?;
        if bytes.is_empty()
            || bytes.len() > 64000
            || !bytes.len().is_multiple_of(2)
            || offset.saturating_add(bytes.len() / 2) > 480000
        {
            return Err(invalid());
        }
        let pcm = bytes
            .chunks_exact(2)
            .map(|pair| i16::from_le_bytes([pair[0], pair[1]]))
            .collect();
        let port = g
            .services()
            .inference
            .as_deref()
            .ok_or_else(|| ApiError::new(503, "engine-unavailable", "Local ASR unavailable"))?;
        let text = port
            .dictation(format!("{session}/{id}"), offset, pcm)
            .await?;
        Ok(Response::json(
            200,
            &json!({"text":text,"sample_offset":offset + bytes.len()/2}),
        ))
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

fn valid_start(body: &Value) -> bool {
    body.as_object().is_some_and(|obj| {
        let known = obj.keys().all(|k| {
            matches!(
                k.as_str(),
                "schema"
                    | "client_id"
                    | "language"
                    | "privacy"
                    | "muted"
                    | "voice_id"
                    | "asr_engine"
                    | "tts_engine"
            )
        });
        let short = |key: &str| {
            obj.get(key).is_none_or(|v| {
                v.as_str()
                    .is_some_and(|s| (1..=128).contains(&s.chars().count()))
            })
        };
        let provider = [body["asr_engine"].as_str(), body["tts_engine"].as_str()]
            .into_iter()
            .flatten()
            .any(remote_engine);
        known
            && body["schema"].as_f64() == Some(1.0)
            && body["client_id"].as_str().is_some_and(valid_uuid)
            && body["language"].as_str().is_some_and(speech_tag)
            && (body["privacy"] == "provider_speech"
                || (body["privacy"] == "local_speech" && !provider))
            && body["muted"].is_boolean()
            && short("voice_id")
            && short("asr_engine")
            && short("tts_engine")
    })
}

fn start<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = speech::check_session(g, &path_id(p, "sid"), true).await?;
        let body = start_body(req.body_json().await?)?;
        let readiness = readiness(g).await;
        let refusal = |status, kind| {
            ApiError::new(status, kind, "Live voice is not available for this request")
        };
        if !valid_start(&body) {
            return Err(refusal(400, "invalid_request"));
        }
        let Some(host) =
            g.services().voice_media.as_deref().filter(|_| {
                readiness.admits(body["asr_engine"].as_str(), body["tts_engine"].as_str())
            })
        else {
            return Err(refusal(425, "engines_not_ready"));
        };
        let data = host
            .start(LiveStart {
                session,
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
        let data = if req.method == "DELETE" {
            if !host.close(sid, id).await? {
                return Err(missing());
            }
            json!({"closed": true})
        } else {
            host.snapshot(sid, id).await?.ok_or_else(missing)?
        };
        Ok(Response::json(200, &data))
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
