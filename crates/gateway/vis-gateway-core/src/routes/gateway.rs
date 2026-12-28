mod metrics;

pub(super) const ROUTES: super::Area = &[
    (crate::Method::Get, "/metrics", metrics::get),
    (crate::Method::Get, "/v1/proxy", proxy),
    (crate::Method::Get, "/v1/capabilities", capabilities),
    (crate::Method::Post, "/v1/clients", register),
    (crate::Method::Delete, "/v1/clients/:cid", release),
];

use super::common::answer;
use crate::{
    ApiError, Gateway, Params, Request, Response, Status,
    contract_data::*,
    http::decode,
    leases,
    ports::BoxFuture,
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

fn proxy<'a>(
    g: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let data = match &g.services().site {
            Some(host) => host.proxy().await?,
            None => None,
        }.unwrap_or_else(|| json!({"is_enabled":false,"port":null,"allowed_domains":[],"denied_domains":[],"ports":[]}));
        Ok(Response::json(200, &data))
    })
}

/// The body of a client that asks for a lease.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ClientBody {
    pid: Sent<i64>,
    kind: Sent<String>,
    name: Sent<String>,
}

#[derive(Serialize)]
struct ClientLease<'a> {
    client_id: &'a str,
    status: Status<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extensions: Option<Value>,
}

pub(super) fn register<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let ClientBody { pid, kind, name } = fields(request.body_json().await?);
        if !name.is_empty() {
            if !name.value().is_some_and(|name| valid_name(name)) {
                return Err(ApiError::new(
                    400,
                    "invalid-request",
                    "Invalid SDK owner name",
                ));
            }
            if !request.is_owned_stdio()
                && !matches!(
                    request.admission,
                    Some(crate::Admission::Gateway { exact: true })
                )
            {
                return Err(ApiError::new(
                    403,
                    "permission-denied",
                    "A named SDK client needs the gateway token",
                ));
            }
        }
        let id = gateway
            .ports
            .random
            .uuid()
            .ok_or_else(|| ApiError::new(500, "engine-error", "Cannot allocate a client id"))?;
        let effects = gateway.leases.lock().step(leases::Input::Register {
            id: id.clone(),
            pid: pid.into_value(),
            kind: kind.into_value(),
            name: name.into_value(),
            now: gateway.ports.clock.monotonic_ms(),
        });
        gateway.release_lease_resources(effects.removed).await;
        answer(
            200,
            json!(ClientLease {
                client_id: &id,
                status: gateway.status().await,
                extensions: gateway.ready().then(super::extensions),
            }),
        )
    })
}

fn valid_name(name: &str) -> bool {
    name.len() <= 128
        && name
            .as_bytes()
            .first()
            .is_some_and(u8::is_ascii_alphanumeric)
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"._-".contains(&b))
}

pub(super) fn release<'a>(
    gateway: &'a Gateway,
    _: &'a Request,
    params: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let raw = params.get("cid").unwrap_or_default();
        let id = decode(raw, false).unwrap_or_else(|| raw.into());
        let effects = gateway.leases.lock().step(leases::Input::Release(&id));
        gateway.release_lease_resources(effects.removed).await;
        Ok(Response::json(
            200,
            &json!({"released": true, "status": gateway.status().await}),
        ))
    })
}

pub(super) fn capabilities<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        use vis_contract::voice::SpeechDirection;
        let voice = super::speech::caps(gateway, SpeechDirection::Transcribe).await;
        let speech = super::speech::caps(gateway, SpeechDirection::Synthesize).await;
        Ok(Response::json(
            200,
            &json!({
                "version": 1, "protocol": gateway.protocol(), "compatibility": gateway.verdict(request).wire(),
                "addresses": gateway.config.addresses,
                "session_runtime_selection": true, "session_create_client_extensions": true,
                "owner_turn_wait": true, "attachment_update_event": "turn.attachment_updated",
                "features": {
                    "chat": {"enabled": true}, "attachments": attachments(),
                    "voice": voice, "speech": speech, "push": super::devices::status(gateway).await?,
                }
            }),
        ))
    })
}

fn attachments() -> Value {
    let audio = [
        "audio/aac",
        "audio/aiff",
        "audio/amr",
        "audio/flac",
        "audio/mp4",
        "audio/mpeg",
        "audio/ogg",
        "audio/wav",
        "audio/x-caf",
    ];
    let video = ["video/mp4", "video/quicktime"];
    let types = [
        "image/jpeg",
        "image/png",
        "image/gif",
        "image/webp",
        "image/bmp",
        "image/heic",
        "image/heif",
        "image/avif",
        "application/csv",
        "application/gzip",
        "application/pdf",
        "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
        "application/x-csv",
        "application/x-gzip",
        "application/x-ndjson",
        "application/x-zip",
        "application/x-zip-compressed",
        "application/xhtml+xml",
        "application/zip",
        "text/comma-separated-values",
        "text/csv",
        "text/html",
        "text/markdown",
        "text/tab-separated-values",
        "text/tsv",
        "text/x-csv",
        "text/x-markdown",
        "text/x-tsv",
    ];
    json!({"enabled": true, "transport": "inline-base64", "media_types": ([types.as_slice(), &video, &audio].concat()),
        "video_media_types": video, "audio_media_types": audio, "max_files": MAX_FILES,
        "max_file_bytes": MAX_FILE_BYTES, "max_video_bytes": MAX_VIDEO_BYTES, "max_audio_bytes": MAX_AUDIO_BYTES})
}
