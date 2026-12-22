//! Batch speech. Shared handlers also serve batch voice.

use super::common::{invalid, not_found, path_id};
use crate::{
    ApiError, Body, Gateway, Method, Params, Request, Response,
    ports::{
        Audio, DictationSession, Direction, Inference, SpeechBatch, SpeechCatalog, SpeechEngine,
        SpeechModel, SpeechWork, VoiceClip,
    },
    services::ApiFuture,
};
use serde_json::{Value, json};
use std::task::Poll;
use vis_codec::sse;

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

fn direction(req: &Request) -> Direction {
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
        Direction::Transcribe
    } else {
        Direction::Synthesize
    }
}

fn noun(dir: Direction) -> &'static str {
    match dir {
        Direction::Synthesize => "speech synthesis",
        Direction::Transcribe => "speech transcription",
    }
}

fn batch_event(dir: Direction) -> &'static str {
    match dir {
        Direction::Synthesize => "speech.job",
        Direction::Transcribe => "voice.job",
    }
}

fn public_engine(engine: &SpeechEngine) -> Value {
    let mut row = json!({"id": engine.id, "label": engine.label});
    if engine.voice_import {
        row["is_voice_import"] = json!(true);
    }
    row
}

fn selected(cat: &SpeechCatalog) -> Option<&SpeechEngine> {
    cat.selected
        .as_ref()
        .and_then(|id| cat.engines.iter().find(|e| &e.id == id))
        .or_else(|| cat.engines.first())
}

pub(super) async fn caps(g: &Gateway, dir: Direction) -> Value {
    let mut engines = vec![];
    let mut chosen = None;
    let mut model = json!({"status": "unavailable"});
    if g.services().inference.is_none() {
        model["reason"] = json!(INFERENCE_UNAVAILABLE);
    }
    if let Some(port) = g.services().inference.as_deref()
        && let Ok(cat) = port.speech_catalog(dir).await
    {
        if let Some(engine) = selected(&cat) {
            chosen = Some(engine.id.clone());
            model = read_model(port, model_query(dir, engine, None), false).await;
        }
        for engine in &cat.engines {
            let mut view = public_engine(engine);
            if dir == Direction::Synthesize
                && let Ok(voices) = port.voices(engine.id.clone()).await
            {
                view["voices"] = json!(voices);
            }
            engines.push(view);
        }
    }
    let synthesis = dir == Direction::Synthesize;
    let work = if synthesis {
        "synthesizing"
    } else {
        "transcribing"
    };
    let mut answer = json!({"transport": "audio/wav", "is_async": true, "progress": "sse",
        "phases": ["uploading", "queued", "preparing", work, "done", "failed"],
        "progress_event": batch_event(dir), "model": model, "engines": engines, "selected": chosen});
    if synthesis {
        answer["is_enabled"] = json!(chosen.is_some());
        answer["synthesis"] = json!("gateway-local");
        answer["inline_max_chars"] = json!(INLINE_LIMIT);
        answer["max_chars"] = json!(TEXT_LIMIT);
    } else {
        answer["enabled"] = json!(chosen.is_some());
        answer["transcription"] = json!("gateway-local");
    }
    answer
}

fn keyword(value: &str) -> Option<&str> {
    let value = value.trim_matches(|c| c <= '\u{20}');
    (!value.is_empty()).then_some(value)
}

async fn engine<'a>(
    g: &'a Gateway,
    req: &Request,
    dir: Direction,
) -> Result<(&'a dyn Inference, SpeechEngine), ApiError> {
    let id = req.query_raw("engine");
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
) -> Result<DictationSession, ApiError> {
    let facts = super::sessions::lookup(g, id)
        .await?
        .ok_or_else(|| not_found("session", id))?;
    let archived = if !write || facts.session.archived_at.is_some() {
        facts.session.archived_at.is_some()
    } else if let Some(group) = &facts.session.group_id {
        g.services()
            .store
            .group_get(group.clone())
            .await?
            .is_some_and(|group| group.archived_at.is_some())
    } else {
        false
    };
    if write && archived {
        let msg = "this session is archived and read-only - unarchive it to keep working";
        return Err(ApiError::new(409, "session-archived", msg)
            .public(msg)
            .extra("session_id", facts.session.id));
    }
    Ok(DictationSession {
        id: facts.session.id,
        title: facts.session.title,
    })
}

fn model_query(dir: Direction, engine: &SpeechEngine, req: Option<&Request>) -> SpeechModel {
    let voice = req
        .filter(|_| dir == Direction::Synthesize)
        .and_then(|req| req.query_str("voice_id"));
    // An engine whose own assets are opt-in needs the same acceptance as a named voice,
    // so a client can accept terms before a download that starts without a voice.
    let license_accepted = dir == Direction::Synthesize
        && req
            .and_then(|req| req.query_str("is_license_accepted"))
            .as_deref()
            == Some("true");
    SpeechModel {
        direction: dir,
        engine: engine.id.clone(),
        voice,
        license_accepted,
    }
}

async fn read_model(port: &dyn Inference, query: SpeechModel, prepare: bool) -> Value {
    let state = if prepare {
        port.prepare(query).await
    } else {
        port.speech_readiness(query).await
    };
    state.unwrap_or_else(|e| json!({"status": "failed", "error": e.message()}))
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
                return Ok(Response::json(
                    200,
                    &json!({"engine":engine.id,"status":"failed",
                    "reason":INFERENCE_UNAVAILABLE,"error":"Local speech inference is unavailable."}),
                ));
            }
        }
        let (port, engine) = engine(g, req, dir).await?;
        let mut state = read_model(
            port,
            model_query(dir, &engine, Some(req)),
            req.method == "POST",
        )
        .await;
        state["engine"] = json!(engine.id);
        Ok(Response::json(200, &state))
    })
}

fn not_ready(dir: Direction, model: Value) -> ApiError {
    let msg = model["error"]
        .as_str()
        .map(str::to_owned)
        .unwrap_or_else(|| {
            format!(
                "the {} engine is not ready ({})",
                noun(dir),
                model["status"].as_str().unwrap_or("unavailable")
            )
        });
    ApiError::new(425, "engine-not-ready", msg).extra("model", model)
}

fn wav(bytes: &[u8]) -> bool {
    bytes.len() >= 44 && bytes.starts_with(b"RIFF") && bytes.get(8..12) == Some(b"WAVE".as_slice())
}

fn audio_response(audio: Audio) -> Response {
    let len = audio.bytes.len();
    let mut response = Response::bytes(
        200,
        audio.media_type.as_deref().unwrap_or("audio/wav"),
        audio.bytes,
    );
    response.headers.insert("content-length", len.to_string());
    response.headers.insert("cache-control", "no-store");
    response
}

// Convert any value to text before trimming text and voice. Do not check the type.
fn string(value: &Value) -> String {
    value.as_str().map_or_else(
        || {
            if value.is_null() {
                String::new()
            } else {
                value.to_string()
            }
        },
        str::to_owned,
    )
}

pub(super) fn submit<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = if p.get("sid").is_some() {
            Some(check_session(g, &path_id(p, "sid"), false).await?)
        } else {
            None
        };
        let dir = direction(req);
        let (port, engine) = engine(g, req, dir).await?;
        let reply = match dir {
            Direction::Transcribe => {
                let model = read_model(port, model_query(dir, &engine, None), false).await;
                if model["status"] != "ready" {
                    return Err(not_ready(dir, model));
                }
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
                    preserve_audio: match req.query_str("preserve_audio").as_deref() {
                        None | Some("false") => false,
                        Some("true") => true,
                        _ => return Err(invalid("preserve_audio must be true or false")),
                    },
                })
                .await
                .map_err(|e| ApiError::new(400, "transcription-failed", e.message()))?
            }
            Direction::Synthesize => {
                let body = req.body_json().await?;
                let text = string(&body["text"]);
                let text = text.trim_matches(|c| c <= '\u{20}');
                if text.is_empty() {
                    return Err(invalid("body must be JSON with a non-empty \"text\""));
                }
                let seed = if body["seed"].is_null() {
                    None
                } else {
                    Some(
                        body["seed"]
                            .as_u64()
                            .filter(|seed| *seed <= i32::MAX as u64)
                            .ok_or_else(|| {
                                invalid("\"seed\" must be an integer from 0 to 2147483647")
                            })? as u32,
                    )
                };
                let language = match body.get("language").and_then(Value::as_str) {
                    None | Some("auto") => None,
                    Some(tag) if super::voice::speech_tag(tag) => Some(tag.to_owned()),
                    Some(_) => {
                        return Err(invalid(
                            "\"language\" must be a lowercase BCP 47 tag such as pl or pt-br, or auto",
                        ));
                    }
                };
                if body
                    .get("language")
                    .is_some_and(|v| !v.is_null() && !v.is_string())
                {
                    return Err(invalid("\"language\" must be a string"));
                }
                let len = text.encode_utf16().count();
                if len > TEXT_LIMIT {
                    return Err(ApiError::new(
                        413,
                        "text-too-long",
                        format!("text is longer than {TEXT_LIMIT} characters"),
                    ));
                }
                let model = read_model(port, model_query(dir, &engine, None), false).await;
                if model["status"] != "ready" {
                    return Err(not_ready(dir, model));
                }
                let work = SpeechWork {
                    engine: engine.id,
                    voice: keyword(&string(&body["voice"])).map(str::to_owned),
                    text: text.into(),
                    seed,
                    language,
                };
                let failure = |e: ApiError| {
                    if e.status == 400 {
                        e
                    } else {
                        ApiError::new(500, "synthesis-failed", e.message())
                    }
                };
                if len <= INLINE_LIMIT {
                    return Ok(audio_response(
                        port.synthesize(work).await.map_err(failure)?,
                    ));
                }
                port.submit(SpeechBatch::Synthesize(work))
                    .await
                    .map_err(failure)?
            }
        };
        Ok(Response::json(202, &reply))
    })
}

fn missing_job(dir: Direction, id: &str) -> ApiError {
    ApiError::new(404, "job-not-found", format!("unknown {} job", noun(dir))).extra("job_id", id)
}

async fn job_row(g: &Gateway, id: &str) -> Result<Option<Value>, ApiError> {
    match g.services().inference.as_deref() {
        Some(port) => port.speech_job(id.into()).await,
        None => Ok(None),
    }
}

fn owns(row: &Value, dir: Direction) -> bool {
    row["direction"]
        == match dir {
            Direction::Synthesize => "synthesize",
            Direction::Transcribe => "transcribe",
        }
}

pub(super) fn job<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "job-id");
        let dir = direction(req);
        let row = job_row(g, &id).await?;
        if req.method == "DELETE" && row.as_ref().is_none_or(|row| owns(row, dir)) {
            if let Some(port) = g.services().inference.as_deref() {
                port.forget_speech_job(id).await?;
            }
            return Ok(Response::json(200, &json!({"is_forgotten": true})));
        }
        let row = row
            .filter(|row| owns(row, dir))
            .ok_or_else(|| missing_job(dir, &id))?;
        Ok(Response::json(200, &row))
    })
}

fn audio<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "job-id");
        let dir = Direction::Synthesize;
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
            audio.media_type = row["audio"]["media_type"].as_str().map(str::to_owned);
            audio
        } else {
            let msg = row["error"]
                .as_str()
                .unwrap_or("the speech synthesis job has no audio yet");
            return Err(ApiError::new(425, "audio-not-ready", msg).extra("job", row));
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
        let id = path_id(p.clone(), "job-id");
        let dir = direction(req);
        // An event producer can supply snapshots before an inference host is bound.
        if g.services().inference.is_none() && g.services().events.sources().is_some() {
            return match dir {
                Direction::Synthesize => super::events::speech_job(g, req, p).await,
                Direction::Transcribe => super::events::voice_job(g, req, p).await,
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
                Poll::Ready(Some(row)) => {
                    done = row["is_done"] == true;
                    tick = None;
                    return Poll::Ready(sse::encode_job_frame(batch_event(dir), &row).ok());
                }
                Poll::Ready(None) => return Poll::Ready(None),
                Poll::Pending => {}
            }
            let delay = tick.get_or_insert_with(|| {
                let clock = clock.clone();
                let delay: crate::ports::LocalBoxFuture<'static, ()> =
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
        let (port, engine) = engine(g, req, Direction::Synthesize).await?;
        if req.method == "GET" {
            let voices = port.voices(engine.id.clone()).await?;
            return Ok(Response::json(
                200,
                &json!({"engine": public_engine(&engine), "voices": voices}),
            ));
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
            name: req.query_str("name"),
            language: req.query_str("lang"),
            text: req.query_str("text"),
        };
        let voice = port.import_voice(engine.id, clip).await?;
        Ok(Response::json(201, &json!({"voice": voice})))
    })
}

fn voice<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let (port, engine) = engine(g, req, Direction::Synthesize).await?;
        let id = path_id(p, "voice-id");
        let missing = || ApiError::new(404, "voice-not-found", "no imported voice with that id");
        if req.method == "PATCH" {
            let body = req.body_json().await?;
            if !body.as_object().is_some_and(|obj| {
                !obj.is_empty()
                    && obj.iter().all(|(k, v)| {
                        matches!(k.as_str(), "name" | "language" | "text")
                            && (v.is_null() || v.is_string())
                    })
            }) {
                return Err(invalid(
                    "body must be a JSON object with string \"name\", \"language\" or \"text\"",
                ));
            }
            if !engine.voice_import {
                return Err(cannot_import(&engine, "does not keep voices of its own"));
            }
            let voice = port
                .update_voice(engine.id, id, body)
                .await?
                .ok_or_else(missing)?;
            Ok(Response::json(200, &json!({"voice": voice})))
        } else {
            if !engine.voice_import {
                return Err(cannot_import(&engine, "does not keep voices of its own"));
            }
            if !port.forget_voice(engine.id, id).await? {
                return Err(missing());
            }
            Ok(Response::json(200, &json!({"is_forgotten": true})))
        }
    })
}

fn sample<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let missing = || ApiError::new(404, "sample-not-found", "no sample for that voice");
        if g.services().inference.is_none() {
            absent::engine(req, Direction::Synthesize)?;
            return Err(missing());
        }
        let (port, engine) = engine(g, req, Direction::Synthesize).await?;
        let sample = port
            .voice_sample(engine.id, path_id(p, "voice-id"))
            .await
            .map_err(|e| ApiError::new(502, "sample-failed", e.message()))?
            .ok_or_else(missing)?;
        Ok(audio_response(sample))
    })
}
