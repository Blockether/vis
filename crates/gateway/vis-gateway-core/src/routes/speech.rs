//! Batch speech. Shared handlers also serve batch voice.

use super::common::{answer, invalid, not_found, path_id};
use crate::{
    ApiError, Body, Gateway, Header, HeaderText, Method, Param, Params, QueryKey, Request,
    Response,
    ports::{
        Audio, Inference, SpeechBatch, SpeechCatalog, SpeechEngine, SpeechModel, SpeechSession,
        SpeechWork, VoiceClip,
    },
    services::ApiFuture,
    views::{Exact, Sent, fields},
};
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::task::Poll;
use vis_codec::sse;
use vis_contract::{
    nullable::Nullable,
    voice::{
        Forgotten, ImportedVoice, SpeechDirection, SpeechJob, SpeechModelState, SpeechModelStatus,
        SpeechVoices, SynthesisEngine, VoiceEdit, VoiceEngine, VoiceModel,
    },
};

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/speech", submit),
    (Method::Post, "/v1/sessions/:sid/speech", submit),
    (Method::Get, "/v1/speech/model", model),
    (Method::Post, "/v1/speech/model", model),
    (Method::Get, "/v1/speech/jobs/:job-id", job),
    (Method::Delete, "/v1/speech/jobs/:job-id", job),
    (Method::Get, "/v1/speech/jobs/:job-id/events", events),
    (Method::Get, "/v1/speech/jobs/:job-id/audio", audio),
    (Method::Get, "/v1/speech/voices", voices),
    (Method::Post, "/v1/speech/voices", voices),
    (Method::Delete, "/v1/speech/voices/:voice-id", voice),
    (Method::Patch, "/v1/speech/voices/:voice-id", voice),
    (Method::Get, "/v1/speech/voices/:voice-id/sample", sample),
];

mod absent;

const INLINE_LIMIT: usize = 280;
const TEXT_LIMIT: usize = 20_000;
const INFERENCE_UNAVAILABLE: &str = "inference-unavailable";

fn direction(req: &Request) -> SpeechDirection {
    if req
        .path
        .split('/')
        .nth(if req.path.starts_with("/v1/sessions/") {
            4
        } else {
            2
        })
        == Some("voice")
    {
        SpeechDirection::Transcribe
    } else {
        SpeechDirection::Synthesize
    }
}

fn noun(dir: SpeechDirection) -> &'static str {
    match dir {
        SpeechDirection::Synthesize => "speech synthesis",
        SpeechDirection::Transcribe => "speech transcription",
    }
}

fn batch_event(dir: SpeechDirection) -> &'static str {
    match dir {
        SpeechDirection::Synthesize => "speech.job",
        SpeechDirection::Transcribe => "voice.job",
    }
}

fn public_engine(engine: &SpeechEngine) -> VoiceEngine {
    VoiceEngine {
        id: engine.id.clone(),
        label: Some(engine.label.clone()),
        is_voice_import: engine.voice_import.then_some(true),
    }
}

fn selected(cat: &SpeechCatalog) -> Option<&SpeechEngine> {
    cat.selected
        .as_ref()
        .and_then(|id| cat.engines.iter().find(|e| &e.id == id))
        .or_else(|| cat.engines.first())
}

pub(super) async fn caps(g: Option<&Gateway>, dir: SpeechDirection) -> Capability {
    let mut engines = vec![];
    let mut chosen = None;
    let mut model = SpeechModelState::new(SpeechModelStatus::Unavailable);
    let inference = g.and_then(|g| g.services().inference.as_deref());
    if inference.is_none() {
        model.reason = Some(INFERENCE_UNAVAILABLE.into());
    }
    if let Some(port) = inference
        && let Ok(cat) = port.speech_catalog(dir).await
    {
        if let Some(engine) = selected(&cat) {
            chosen = Some(engine.id.clone());
            model = read_model(port, model_query(dir, engine, None), false).await;
        }
        for engine in &cat.engines {
            let voices = match dir {
                SpeechDirection::Synthesize => port.voices(engine.id.clone()).await.ok(),
                SpeechDirection::Transcribe => None,
            };
            let VoiceEngine {
                id,
                label,
                is_voice_import,
            } = public_engine(engine);
            engines.push(SynthesisEngine {
                id,
                label,
                is_voice_import,
                voices,
            });
        }
    }
    let synthesis = dir == SpeechDirection::Synthesize;
    let work = if synthesis {
        "synthesizing"
    } else {
        "transcribing"
    };
    let is_enabled = chosen.is_some();
    Capability {
        transport: "audio/wav",
        is_async: true,
        progress: "sse",
        phases: ["uploading", "queued", "preparing", work, "done", "failed"],
        progress_event: batch_event(dir),
        model,
        engines,
        selected: chosen,
        work: if synthesis {
            CapabilityWork::Synthesis {
                is_enabled,
                synthesis: "gateway-local",
                inline_max_chars: INLINE_LIMIT,
                max_chars: TEXT_LIMIT,
            }
        } else {
            CapabilityWork::Transcription {
                enabled: is_enabled,
                transcription: "gateway-local",
            }
        },
    }
}

/// What the gateway tells a client about batch speech in one direction.
#[derive(Serialize)]
pub(super) struct Capability {
    transport: &'static str,
    is_async: bool,
    progress: &'static str,
    phases: [&'static str; 6],
    progress_event: &'static str,
    model: SpeechModelState,
    engines: Vec<SynthesisEngine>,
    selected: Option<String>,
    #[serde(flatten)]
    work: CapabilityWork,
}

#[derive(Serialize)]
#[serde(untagged)]
enum CapabilityWork {
    Synthesis {
        is_enabled: bool,
        synthesis: &'static str,
        inline_max_chars: usize,
        max_chars: usize,
    },
    Transcription {
        enabled: bool,
        transcription: &'static str,
    },
}

fn keyword(value: &str) -> Option<&str> {
    let value = value.trim_matches(|c| c <= '\u{20}');
    (!value.is_empty()).then_some(value)
}

async fn engine<'a>(
    g: &'a Gateway,
    req: &Request,
    dir: SpeechDirection,
) -> Result<(&'a dyn Inference, SpeechEngine), ApiError> {
    let id = req.query_raw(QueryKey::Engine);
    let id = id.as_deref().and_then(keyword);
    let port = g.services().inference.as_deref();
    let cat = if let Some(port) = port {
        port.speech_catalog(dir).await.unwrap_or_default()
    } else {
        SpeechCatalog::default()
    };
    if cat.engines.is_empty() && id.is_some() {
        absent::engine(req, dir)?;
    }
    let engine = match id {
        Some(id) => cat.engines.iter().find(|e| e.id == id),
        None => selected(&cat),
    };
    match (engine, port, id) {
        (Some(engine), Some(port), _) => Ok((port, engine.clone())),
        (_, _, Some(id)) => Err(ApiError::new(
            400,
            "unknown-engine",
            format!("unknown {} engine: {}", noun(dir), name(id)),
        )
        .extra(
            "engines",
            json!(cat.engines.iter().map(public_engine).collect::<Vec<_>>()),
        )),
        _ => {
            let message = format!("no {} engine is available", noun(dir));
            Err(ApiError::new(501, "engine-unavailable", &message).public(message))
        }
    }
}

fn name(kw: &str) -> &str {
    if kw == "/" {
        kw
    } else {
        kw.split_once('/').map_or(kw, |(_, local)| local)
    }
}

pub(super) async fn check_session(
    g: &Gateway,
    id: &str,
    write: bool,
) -> Result<SpeechSession, ApiError> {
    let facts = super::sessions::lookup(g, id)
        .await?
        .ok_or_else(|| not_found("session", id))?;
    let archived = if !write || facts.session.archived_at.is_some() {
        facts.session.archived_at.is_some()
    } else {
        super::sessions::is_shelved(g, &facts).await?
    };
    if write && archived {
        let msg = "this session is archived and read-only - unarchive it to keep working";
        return Err(ApiError::new(409, "session-archived", msg)
            .public(msg)
            .extra("session_id", facts.session.id));
    }
    Ok(SpeechSession {
        id: facts.session.id,
        title: facts.session.title,
    })
}

fn model_query(dir: SpeechDirection, engine: &SpeechEngine, req: Option<&Request>) -> SpeechModel {
    let voice = req
        .filter(|_| dir == SpeechDirection::Synthesize)
        .and_then(|req| req.query_owned(QueryKey::VoiceId));
    // An engine whose own assets are opt-in needs the same acceptance as a named voice,
    // so a client can accept terms before a download that starts without a voice.
    let license_accepted = dir == SpeechDirection::Synthesize
        && req
            .and_then(|req| req.query_str(QueryKey::IsLicenseAccepted))
            .as_deref()
            == Some("true");
    SpeechModel {
        direction: dir,
        engine: engine.id.clone(),
        voice,
        license_accepted,
    }
}

async fn read_model(port: &dyn Inference, query: SpeechModel, prepare: bool) -> SpeechModelState {
    let state = if prepare {
        port.prepare(query).await
    } else {
        port.speech_readiness(query).await
    };
    state.unwrap_or_else(|e| SpeechModelState {
        error: Nullable::Value(e.message().to_owned()),
        ..SpeechModelState::new(SpeechModelStatus::Failed)
    })
}

fn model_of(engine: String, state: SpeechModelState) -> VoiceModel {
    VoiceModel {
        status: state.status,
        engine,
        progress: state.progress,
        phase: state.phase,
        reason: state.reason,
        error: state.error,
        licenses: state.licenses,
    }
}

pub(super) fn model<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let dir = direction(req);
        if g.services().inference.is_none() {
            if req.method == "GET" {
                return absent::model(req, dir);
            }
            // A failed state stops the client's prepare loop. A passive GET
            // can still show the built-in catalog but cannot prepare it.
            if let Ok(engine) = absent::engine(req, dir) {
                let state = SpeechModelState {
                    reason: Some(INFERENCE_UNAVAILABLE.into()),
                    error: Nullable::Value("Local speech inference is unavailable.".into()),
                    ..SpeechModelState::new(SpeechModelStatus::Failed)
                };
                return answer(200, model_of(engine.id, state));
            }
        }
        let (port, engine) = engine(g, req, dir).await?;
        let state = read_model(
            port,
            model_query(dir, &engine, Some(req)),
            req.method == "POST",
        )
        .await;
        answer(200, model_of(engine.id, state))
    })
}

/// The engine can work only when its model is ready.
async fn check_model(port: &dyn Inference, query: SpeechModel) -> Result<(), ApiError> {
    let dir = query.direction;
    let model = read_model(port, query, false).await;
    if model.status == SpeechModelStatus::Ready {
        return Ok(());
    }
    let msg = model.error.value().cloned().unwrap_or_else(|| {
        format!(
            "the {} engine is not ready ({})",
            noun(dir),
            model.status.wire()
        )
    });
    Err(ApiError::new(425, "engine-not-ready", msg).extra("model", json!(model)))
}

fn wav(bytes: &[u8]) -> bool {
    bytes.len() >= 44 && bytes.starts_with(b"RIFF") && bytes.get(8..12) == Some(b"WAVE".as_slice())
}

fn audio_response(audio: Audio) -> Response {
    let len = audio.bytes.len();
    let mut response = Response::bytes(
        200,
        audio
            .media_type
            .map_or("audio/wav".into(), HeaderText::Owned),
        audio.bytes,
    );
    response
        .headers
        .insert(Header::ContentLength, len.to_string());
    response.headers.insert(Header::CacheControl, "no-store");
    response
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SpeechBody {
    text: Sent<String>,
    voice: Sent<String>,
    seed: Sent<u32>,
    language: Sent<String>,
}

/// The checked text to speak, for `engine`.
fn speech_work(engine: String, body: SpeechBody) -> Result<SpeechWork, ApiError> {
    let text = body.text.value().map(String::as_str).and_then(keyword);
    let text = text.ok_or_else(|| invalid("body must be JSON with a non-empty \"text\""))?;
    let seed = match body.seed {
        Sent::Absent | Sent::Null => None,
        Sent::Value(seed) if seed <= i32::MAX.unsigned_abs() => Some(seed),
        Sent::Value(_) | Sent::Wrong => {
            return Err(invalid("\"seed\" must be an integer from 0 to 2147483647"));
        }
    };
    let language = match body.language {
        Sent::Absent | Sent::Null => None,
        Sent::Value(tag) if tag == "auto" => None,
        Sent::Value(tag) if super::voice::speech_tag(&tag) => Some(tag),
        Sent::Value(_) => {
            return Err(invalid(
                "\"language\" must be a lowercase BCP 47 tag such as pl or pt-br, or auto",
            ));
        }
        Sent::Wrong => return Err(invalid("\"language\" must be a string")),
    };
    let voice = match body.voice {
        Sent::Absent | Sent::Null => None,
        Sent::Value(voice) => keyword(&voice).map(str::to_owned),
        Sent::Wrong => return Err(invalid("\"voice\" must be a string")),
    };
    if text.encode_utf16().count() > TEXT_LIMIT {
        return Err(ApiError::new(
            413,
            "text-too-long",
            format!("text is longer than {TEXT_LIMIT} characters"),
        ));
    }
    Ok(SpeechWork {
        engine,
        voice,
        text: text.to_owned(),
        seed,
        language,
    })
}

pub(super) fn submit<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = if p.get(Param::Sid).is_some() {
            Some(check_session(g, &path_id(p, Param::Sid), false).await?)
        } else {
            None
        };
        let dir = direction(req);
        let (port, engine) = engine(g, req, dir).await?;
        let query = model_query(dir, &engine, None);
        let job = match dir {
            SpeechDirection::Transcribe => {
                check_model(port, query).await?;
                let bytes = req.body_bytes().await?;
                if !wav(bytes) {
                    return Err(ApiError::new(
                        400,
                        "invalid-audio",
                        "body must be a RIFF/WAVE audio file",
                    ));
                }
                port.submit(SpeechBatch::Transcribe {
                    engine: engine.id,
                    wav: bytes.to_vec(),
                    session,
                    preserve_audio: match req.query_str(QueryKey::PreserveAudio).as_deref() {
                        None | Some("false") => false,
                        Some("true") => true,
                        _ => return Err(invalid("preserve_audio must be true or false")),
                    },
                })
                .await
                .map_err(|e| ApiError::new(400, "transcription-failed", e.message()))?
            }
            SpeechDirection::Synthesize => {
                let work = speech_work(engine.id, fields(req.body_json().await?))?;
                check_model(port, query).await?;
                let failure = |e: ApiError| {
                    if e.status == 400 {
                        e
                    } else {
                        ApiError::new(500, "synthesis-failed", e.message())
                    }
                };
                if work.text.encode_utf16().count() <= INLINE_LIMIT {
                    return Ok(audio_response(
                        port.synthesize(work).await.map_err(failure)?,
                    ));
                }
                port.submit(SpeechBatch::Synthesize(work))
                    .await
                    .map_err(failure)?
            }
        };
        answer(202, job)
    })
}

fn missing_job(dir: SpeechDirection, id: &str) -> ApiError {
    ApiError::new(404, "job-not-found", format!("unknown {} job", noun(dir))).extra("job_id", id)
}

async fn job_row(g: &Gateway, id: &str) -> Result<Option<SpeechJob>, ApiError> {
    match g.services().inference.as_deref() {
        Some(port) => port.speech_job(id.into()).await,
        None => Ok(None),
    }
}

fn owns(job: &SpeechJob, dir: SpeechDirection) -> bool {
    job.direction == Some(dir)
}

pub(super) fn job<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::JobId);
        let dir = direction(req);
        let row = job_row(g, &id).await?;
        if req.method == "DELETE" && row.as_ref().is_none_or(|row| owns(row, dir)) {
            if let Some(port) = g.services().inference.as_deref() {
                port.forget_speech_job(id).await?;
            }
            return answer(200, Forgotten { is_forgotten: true });
        }
        let row = row
            .filter(|row| owns(row, dir))
            .ok_or_else(|| missing_job(dir, &id))?;
        answer(200, row)
    })
}

fn audio<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::JobId);
        let dir = SpeechDirection::Synthesize;
        let row = job_row(g, &id).await?;
        let row = row
            .filter(|row| owns(row, dir))
            .ok_or_else(|| missing_job(dir, &id))?;
        let audio = g
            .services()
            .inference
            .as_ref()
            .ok_or_else(|| missing_job(dir, &id))?
            .job_audio(id)
            .await?;
        let audio = if let Some(mut audio) = audio {
            audio.media_type = row.audio.map(|audio| audio.media_type);
            audio
        } else {
            let error = row.error.as_deref();
            let msg = error.unwrap_or("the speech synthesis job has no audio yet");
            return Err(ApiError::new(425, "audio-not-ready", msg).extra("job", json!(row)));
        };
        Ok(audio_response(audio))
    })
}

pub(super) fn events<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::JobId);
        let dir = direction(req);
        // An event producer can supply snapshots before an inference host is bound.
        if g.services().inference.is_none() && g.services().events.sources().is_some() {
            return match dir {
                SpeechDirection::Synthesize => super::events::speech_job(g, req, p).await,
                SpeechDirection::Transcribe => super::events::voice_job(g, req, p).await,
            };
        }
        let row = job_row(g, &id).await?;
        if !row.is_some_and(|row| owns(&row, dir)) {
            return Err(missing_job(dir, &id));
        }
        let mut updates = g
            .services()
            .inference
            .as_ref()
            .ok_or_else(|| missing_job(dir, &id))?
            .job_updates(id)
            .await?;
        let clock = g.ports().clock.clone();
        let mut tick = None;
        let mut done = false;
        let poll = move |cx: &mut std::task::Context<'_>| {
            if done {
                return Poll::Ready(None);
            }
            match updates.as_mut().poll_next(cx) {
                Poll::Ready(Some(job)) => {
                    done = job.is_done;
                    tick = None;
                    return Poll::Ready(
                        sse::encode_job_frame(batch_event(dir), Some(&job.id), &job).ok(),
                    );
                }
                Poll::Ready(None) => return Poll::Ready(None),
                Poll::Pending => {}
            }
            let delay = tick.get_or_insert_with(|| {
                let clock = clock.clone();
                let delay: crate::ports::BoxFuture<'static, ()> =
                    Box::pin(async move { clock.sleep(sse::HEARTBEAT_MS).await });
                delay
            });
            if delay.as_mut().poll(cx).is_ready() {
                tick = None;
                return Poll::Ready(Some(sse::HEARTBEAT.as_bytes().to_vec()));
            }
            Poll::Pending
        };
        Ok(Response::sse(Body::Stream(Box::pin(JobStream(poll)))))
    })
}

struct JobStream<F>(F);
impl<F: FnMut(&mut std::task::Context<'_>) -> Poll<Option<Vec<u8>>> + Unpin> futures_core::Stream
    for JobStream<F>
{
    type Item = Vec<u8>;
    fn poll_next(
        mut self: std::pin::Pin<&mut Self>,
        cx: &mut std::task::Context<'_>,
    ) -> Poll<Option<Self::Item>> {
        (self.0)(cx)
    }
}

fn cannot_import(engine: &SpeechEngine, msg: &str) -> ApiError {
    ApiError::new(
        409,
        "voice-import-unsupported",
        format!("{} {msg}", engine.label),
    )
    .extra("engine", engine.id.clone())
}

fn voices<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if req.method == "GET" && g.services().inference.is_none() {
            return absent::voices(req);
        }
        let (port, engine) = engine(g, req, SpeechDirection::Synthesize).await?;
        if req.method == "GET" {
            let voices = port.voices(engine.id.clone()).await?;
            let engine = public_engine(&engine);
            return answer(200, SpeechVoices { engine, voices });
        }
        let bytes = req.body_bytes().await?;
        if !engine.voice_import {
            return Err(cannot_import(
                &engine,
                "cannot learn a voice from a recording",
            ));
        }
        let clip = VoiceClip {
            bytes: bytes.to_vec(),
            name: req.query_owned(QueryKey::Name),
            language: req.query_owned(QueryKey::Lang),
            text: req.query_owned(QueryKey::Text),
        };
        let voice = port.import_voice(engine.id, clip).await?;
        answer(201, ImportedVoice { voice })
    })
}

fn voice<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let (port, engine) = engine(g, req, SpeechDirection::Synthesize).await?;
        let id = path_id(p, Param::VoiceId);
        let missing = || ApiError::new(404, "voice-not-found", "no imported voice with that id");
        if req.method == "PATCH" {
            let changes = serde_json::from_value(req.body_json().await?)
                .map(|Exact(changes)| changes)
                .ok()
                .filter(|changes| *changes != VoiceEdit::default())
                .ok_or_else(|| {
                    invalid(
                        "body must be a JSON object with string \"name\", \"language\" or \"text\"",
                    )
                })?;
            if !engine.voice_import {
                return Err(cannot_import(&engine, "does not keep voices of its own"));
            }
            let voice = port
                .update_voice(engine.id, id, changes)
                .await?
                .ok_or_else(missing)?;
            answer(200, ImportedVoice { voice })
        } else {
            if !engine.voice_import {
                return Err(cannot_import(&engine, "does not keep voices of its own"));
            }
            if !port.forget_voice(engine.id, id).await? {
                return Err(missing());
            }
            answer(200, Forgotten { is_forgotten: true })
        }
    })
}

fn sample<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let missing = || ApiError::new(404, "sample-not-found", "no sample for that voice");
        if g.services().inference.is_none() {
            absent::engine(req, SpeechDirection::Synthesize)?;
            return Err(missing());
        }
        let (port, engine) = engine(g, req, SpeechDirection::Synthesize).await?;
        let sample = port
            .voice_sample(engine.id, path_id(p, Param::VoiceId))
            .await
            .map_err(|e| ApiError::new(502, "sample-failed", e.message()))?
            .ok_or_else(missing)?;
        Ok(audio_response(sample))
    })
}
