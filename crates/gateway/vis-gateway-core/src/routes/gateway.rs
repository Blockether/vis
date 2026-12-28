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
    ApiError, Gateway, Params, Request, Response,
    contract_data::*,
    http::decode,
    leases,
    ports::BoxFuture,
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_contract::{
    gateway::{
        AttachmentCapabilities, AttachmentCapabilitiesTransport, ClientLease, ClientRelease,
        ProtocolCompatibility, ProtocolInfo, ProxyStatus,
    },
    push::PushStatus,
};

fn proxy<'a>(
    _: &'a Gateway,
    _: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    // A proxy of the machine is not built in yet, so no domain has one.
    Box::pin(async move {
        answer(
            200,
            ProxyStatus {
                is_enabled: false,
                port: None,
                allowed_domains: Vec::new(),
                denied_domains: Vec::new(),
                ports: Vec::new(),
            },
        )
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

/// What this gateway can do.
#[expect(clippy::struct_excessive_bools, reason = "each flag is a wire field")]
#[derive(Serialize)]
struct Capabilities<'a> {
    version: u8,
    protocol: ProtocolInfo,
    compatibility: ProtocolCompatibility,
    addresses: &'a [String],
    session_runtime_selection: bool,
    session_create_client_extensions: bool,
    owner_turn_wait: bool,
    attachment_update_event: &'static str,
    features: Features,
}

#[derive(Serialize)]
struct Features {
    chat: Chat,
    attachments: AttachmentCapabilities,
    voice: Value,
    speech: Value,
    push: PushStatus,
}

#[derive(Serialize)]
struct Chat {
    enabled: bool,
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
            ClientLease {
                client_id: id,
                status: gateway.status().await,
            },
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
        answer(
            200,
            ClientRelease {
                released: true,
                status: gateway.status().await,
            },
        )
    })
}

pub(super) fn capabilities<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        use vis_contract::voice::SpeechDirection;
        let owner = request.member().is_none();
        let voice =
            super::speech::caps(owner.then_some(gateway), SpeechDirection::Transcribe).await;
        let speech =
            super::speech::caps(owner.then_some(gateway), SpeechDirection::Synthesize).await;
        answer(
            200,
            Capabilities {
                version: 1,
                protocol: gateway.protocol(),
                compatibility: gateway.verdict(request).wire(),
                addresses: if owner {
                    &gateway.config.addresses
                } else {
                    &[]
                },
                session_runtime_selection: owner,
                session_create_client_extensions: owner,
                owner_turn_wait: owner,
                attachment_update_event: "turn.attachment_updated",
                features: Features {
                    chat: Chat { enabled: true },
                    attachments: attachments(owner),
                    voice,
                    speech,
                    push: if owner {
                        super::devices::status(gateway).await?
                    } else {
                        crate::devices::unavailable()
                    },
                },
            },
        )
    })
}

fn attachments(owner: bool) -> AttachmentCapabilities {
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
    let texts = |list: &[&str]| list.iter().map(|&media| media.into()).collect();
    AttachmentCapabilities {
        enabled: true,
        transport: AttachmentCapabilitiesTransport::InlineBase64,
        media_types: texts(&[types.as_slice(), &video, &audio].concat()),
        video_media_types: Some(texts(&video)),
        audio_media_types: Some(texts(&audio)),
        max_files: MAX_FILES,
        max_file_bytes: MAX_FILE_BYTES,
        max_video_bytes: if owner {
            MAX_VIDEO_BYTES
        } else {
            MAX_FILE_BYTES
        },
        max_audio_bytes: if owner {
            MAX_AUDIO_BYTES
        } else {
            MAX_FILE_BYTES
        },
    }
}
