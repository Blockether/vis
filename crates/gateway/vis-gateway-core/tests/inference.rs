//! Inference route cases for the gateway, the voice transport and the decisions.
//! All inputs are local and no weights are required.

use futures_core::Stream;
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::VecDeque,
    future::poll_fn,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll},
};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::{
        Audio, DecisionFuture, DecisionInput, DecisionRefusal, DecisionUpload, Direction,
        Inference, JobUpdates, LiveReadiness, LocalDecision, Precision, Readiness, Residency,
        SpeechBatch, SpeechCatalog, SpeechEngine, SpeechModel, SpeechWork, VoiceClip,
    },
    services::{
        ApiFuture, DecisionProvider, DecisionRegistry, LiveStart, Services, VoiceMedia, VoiceTicket,
    },
    store::{Group, Session, SessionFacts, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_testkit::assert_schema;

const SID: &str = "00000000-0000-4000-8000-000000000022";
const VID: &str = "00000000-0000-4000-8000-000000000033";
const CLIENT: &str = "00000000-0000-4000-8000-000000000044";
const JOB: &str = "00000000-0000-4000-8000-000000000055";

struct StoredSession {
    archived: bool,
}
impl Store for StoredSession {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: Session {
                    id,
                    kind: "normal".into(),
                    channel: "main".into(),
                    runtime_id: "none".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 1,
                    created_at: 0,
                    owner_id: None,
                    project_id: None,
                    project_position: 0,
                    group_id: self.archived.then(|| "group".into()),
                    favorite_rank: None,
                    archived_at: None,
                    origin: None,
                    imported_from: None,
                    provider: None,
                    project_name: None,
                    model_pref: None,
                    forked_from: None,
                },
                root: None,
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
            }))
        })
    }

    fn group_get(&self, id: String) -> StoreFuture<'_, Option<Group>> {
        Box::pin(async move {
            Ok(self.archived.then(|| Group {
                id,
                project_id: "project".into(),
                name: "Archived".into(),
                color: "blue".into(),
                active_at: 0,
                created_at: 0,
                archived_at: Some(1),
                session_count: 1,
            }))
        })
    }
}

fn gateway(services: Services, auth: bool) -> (Gateway, Rc<ManualClock>) {
    let clock = Rc::new(ManualClock::default());
    let g = Gateway::with_services(
        Config {
            token: "token".into(),
            version: Some("dev".into()),
            force_token: auth,
            ..Config::default()
        },
        Ports {
            clock: clock.clone(),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        services,
    );
    (g, clock)
}

fn stub() -> Gateway {
    gateway(
        Services {
            store: Rc::new(StoredSession { archived: false }),
            ..Default::default()
        },
        false,
    )
    .0
}

fn request(method: &str, path: &str) -> Request {
    header(Request::new(method, path), "x-vis-protocol", "25")
}

fn header(mut req: Request, key: &str, val: &str) -> Request {
    req.headers.insert(key, val);
    req
}

fn body(req: Request, value: &Value) -> Request {
    req.with_body(value.to_string().into_bytes())
}

fn scoped(tail: &str) -> String {
    format!("/v1/sessions/{SID}/{tail}")
}

fn data(response: Response, status: u16, schema: &str) -> Value {
    assert_eq!(response.status, status, "response: {response:?}");
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a JSON response");
    };
    let v: Value = serde_json::from_slice(&bytes).unwrap();
    assert_schema("gateway", schema, &v);
    v
}

fn check(g: &Gateway, req: Request, status: u16, schema: &str) -> Value {
    data(ready(g.handle(req)), status, schema)
}

fn refusal(g: &Gateway, req: Request, status: u16, kind: &str) -> Value {
    let row = check(g, req, status, "error_response");
    assert_eq!(row["error"]["type"], kind, "{row}");
    row["error"].clone()
}

fn decision(g: &Gateway, req: Request, status: u16, reason: &str) -> Value {
    let error = refusal(g, req, status, "error");
    assert_eq!(error["reason"], reason);
    error
}

#[test]
fn no_engine_answers_before_reading_the_body() {
    let g = stub();
    let caps = check(&g, request("GET", "/v1/capabilities"), 200, "capabilities");
    for (name, action, enabled, paths) in [
        (
            "voice",
            "transcription",
            "enabled",
            vec!["/v1/voice".into(), scoped("voice")],
        ),
        (
            "speech",
            "synthesis",
            "is_enabled",
            vec![
                "/v1/speech".into(),
                scoped("speech"),
                "/v1/speech/voices".into(),
            ],
        ),
    ] {
        let cap = &caps["features"][name];
        assert_eq!(cap[enabled], false);
        assert_eq!(cap["engines"], json!([]));
        assert_eq!(cap["selected"], Value::Null);
        assert_eq!(
            cap["model"],
            json!({"status":"unavailable","reason":"inference-unavailable"})
        );
        let model_path = format!("/v1/{name}/model");
        let state = check(&g, request("POST", &model_path), 200, "voice_model");
        assert_eq!(state["status"], "failed");
        assert_eq!(state["reason"], "inference-unavailable");
        assert_eq!(state["error"], "Local speech inference is unavailable.");
        refusal(
            &g,
            request("POST", &format!("{model_path}?engine=bad")),
            400,
            "unknown-engine",
        );
        assert_eq!(cap["progress_event"], format!("{name}.job"));
        // An unknown engine refusal lists every engine of this kind.
        let engines = &if name == "speech" {
            json!([
                {"id": "supertonic-local", "label": "Supertonic (local)"},
                {"id": "zonos3-local", "is_voice_import": true, "label": "ZONOS3-Mini (local)"}
            ])
        } else {
            json!([
                {"id": "gigaam-local", "label": "GigaAM (local)"}
            ])
        };
        for path in paths {
            let unread = request("POST", &path).with_body_reader(Box::pin(async {
                panic!("body read before engine resolution");
            }));
            assert_eq!(
                refusal(&g, unread, 501, "engine-unavailable"),
                json!({"type": "engine-unavailable", "message": format!("no speech {action} engine is available"), "is_public": true})
            );
            let unknown = format!("{path}?engine=x&engine=prefix%2Fnot-here");
            assert_eq!(
                refusal(&g, request("POST", &unknown), 400, "unknown-engine"),
                json!({"type": "unknown-engine", "message": format!("unknown speech {action} engine: not-here"), "engines": engines})
            );
        }
        let missing = format!("/v1/sessions/bad-id/{name}?engine=bad");
        assert_eq!(
            refusal(&g, request("POST", &missing), 404, "session-not-found")["session_id"],
            "bad-id"
        );
    }
    for method in ["DELETE", "PATCH"] {
        let tail = "/some-voice";
        refusal(
            &g,
            request(method, &format!("/v1/speech/voices{tail}")),
            501,
            "engine-unavailable",
        );
    }
}

#[test]
fn no_engine_exposes_the_built_in_read_catalog_only() {
    let g = stub();
    for (route, engine) in [
        ("voice", "gigaam-local"),
        ("speech", "supertonic-local"),
        ("voice/model?engine=gigaam-local", "gigaam-local"),
    ] {
        let path = if route.contains('/') {
            format!("/v1/{route}")
        } else {
            format!("/v1/{route}/model")
        };
        let state = check(&g, request("GET", &path), 200, "voice_model");
        assert_eq!(state, json!({"engine":engine,"status":"absent"}));
    }
    let voices = check(
        &g,
        request("GET", "/v1/speech/voices"),
        200,
        "speech_voices",
    );
    assert_eq!(voices["engine"]["id"], "supertonic-local");
    let rows = voices["voices"].as_array().unwrap();
    // Supertonic presets share one model, so no row carries its own model state.
    assert!(rows.iter().all(|voice| voice.get("model").is_none()));
    assert!(rows.iter().any(|voice| voice["id"] == "M1"));
    assert_eq!(
        refusal(
            &g,
            request("GET", "/v1/speech/voices/missing/sample"),
            404,
            "sample-not-found"
        )["message"],
        "no sample for that voice"
    );
    let unknown = refusal(
        &g,
        request("GET", "/v1/voice/model?engine=other"),
        400,
        "unknown-engine",
    );
    assert_eq!(unknown["engines"][0]["id"], "gigaam-local");
}

#[test]
fn missing_jobs_keep_delete_rules_without_an_engine() {
    let g = stub();
    for (kind, noun) in [("voice", "transcription"), ("speech", "synthesis")] {
        let path = format!("/v1/{kind}/jobs/absent");
        for tail in if kind == "speech" {
            &["", "/events", "/audio"][..]
        } else {
            &["", "/events"][..]
        } {
            let error = refusal(
                &g,
                request("GET", &(path.clone() + tail)),
                404,
                "job-not-found",
            );
            assert_eq!(
                error,
                json!({"type": "job-not-found", "message": format!("unknown speech {noun} job"), "job_id": "absent"})
            );
        }
        assert_eq!(
            check(&g, request("DELETE", &path), 200, "forgotten"),
            json!({"is_forgotten": true})
        );
    }
}

fn live_start() -> Value {
    let value = json!({"schema": 1, "client_id": CLIENT, "language": "en", "privacy": "local_speech", "muted": true});
    assert_schema("voice", "start", &value);
    for language in ["pl", "pl-pl", "auto"] {
        let mut other = value.clone();
        other["language"] = json!(language);
        assert_schema("voice", "start", &other);
    }
    value
}

fn upgrade(path: &str, ticket: &str) -> Request {
    let req = header(Request::new("GET", path), "Upgrade", "websocket");
    let req = header(req, "Connection", "keep-alive, Upgrade");
    header(
        req,
        "Sec-Websocket-Protocol",
        &format!("vis-voice.v1, vis-ticket.{ticket}"),
    )
}

#[test]
fn live_missing_assets_preserve_protocol_auth_lease_and_readiness_order() {
    let (g, _) = gateway(
        Services {
            store: Rc::new(StoredSession { archived: false }),
            ..Default::default()
        },
        true,
    );
    let start = scoped("voice/live");
    let media = scoped(&format!("voice/live/{VID}/media"));
    let auth = |r| header(r, "authorization", "Bearer token");
    let stale = |r| header(r, "x-vis-client-id", CLIENT);
    let caps = auth(request("GET", "/v1/voice/live/capabilities"));
    g.set_readiness(Readiness::Starting);
    let no_protocol = ready(g.handle(Request::new("POST", &start)));
    let no_protocol = data(no_protocol, 426, "incompatible_protocol");
    assert_eq!(no_protocol["error"]["type"], "incompatible_protocol");
    let blocked = ready(g.handle(stale(request("POST", &start))));
    assert!(blocked.headers.get("x-vis-client-lease-unknown").is_none());
    assert_eq!(
        data(blocked, 401, "error_response")["error"]["type"],
        "unauthorized"
    );
    let invalid_ticket = ready(g.handle(stale(upgrade(&media, "bad"))));
    assert!(
        invalid_ticket
            .headers
            .get("x-vis-client-lease-unknown")
            .is_none()
    );
    assert_eq!(
        data(invalid_ticket, 401, "error_response")["error"]["type"],
        "invalid-voice-ticket"
    );
    let starting = ready(g.handle(stale(auth(body(request("POST", &start), &live_start())))));
    assert_eq!(
        starting.headers.get("x-vis-client-lease-unknown"),
        Some(CLIENT)
    );
    assert_eq!(
        data(starting, 503, "error_response")["error"]["type"],
        "store-starting"
    );
    g.set_readiness(Readiness::Ready);
    refusal(
        &g,
        auth(body(request("POST", &start), &json!({"extra": true}))),
        400,
        "invalid_request",
    );
    for language in ["EN", "pl_PL", "english", "pl-pl-x"] {
        let mut wrong = live_start();
        wrong["language"] = json!(language);
        refusal(
            &g,
            auth(body(request("POST", &start), &wrong)),
            400,
            "invalid_request",
        );
    }
    refusal(
        &g,
        auth(body(request("POST", &start), &live_start())),
        425,
        "engines_not_ready",
    );
    let mut engine_keys = live_start();
    engine_keys.as_object_mut().unwrap().remove("client_id");
    engine_keys["client-id"] = json!(CLIENT);
    refusal(
        &g,
        auth(body(request("POST", &start), &engine_keys)),
        425,
        "engines_not_ready",
    );
    engine_keys["client_id"] = json!(CLIENT);
    refusal(
        &g,
        auth(body(request("POST", &start), &engine_keys)),
        500,
        "engine-error",
    );
    let caps = check(&g, caps, 200, "voice_live_capabilities");
    assert_eq!(
        caps["reason"],
        "Install GigaAM with FireRedVAD and either Supertonic or ZONOS3-Mini."
    );
    assert_eq!(caps["engines"]["asr"]["max_samples"], 720000);
    assert_eq!(caps["engines"]["tts"]["max_characters"], 600);
    assert_eq!(caps["available"], false);
    assert_eq!(caps["enabled"], true);
    for method in ["GET", "DELETE"] {
        refusal(
            &g,
            auth(request(method, &scoped(&format!("voice/live/{VID}")))),
            404,
            "voice-not-found",
        );
    }
    refusal(
        &g,
        auth(request("GET", &media)),
        401,
        "invalid-voice-ticket",
    );
    let media_over_http = ready(g.handle(Request::new("GET", &media)));
    data(media_over_http, 426, "incompatible_protocol");
    refusal(&stub(), upgrade(&media, ""), 401, "invalid-voice-ticket");
    let archived = gateway(
        Services {
            store: Rc::new(StoredSession { archived: true }),
            ..Default::default()
        },
        false,
    )
    .0;
    assert_eq!(
        refusal(&archived, request("POST", &start), 409, "session-archived")["session_id"],
        SID
    );
    refusal(
        &archived,
        request("POST", &scoped("speech")),
        501,
        "engine-unavailable",
    );
}

#[test]
fn decisions_keep_catalog_and_validation_order_without_an_engine() {
    let g = stub();
    let list = check(
        &g,
        request("GET", "/v1/decisions/models"),
        200,
        "decision_models",
    );
    let rows = list["models"].as_array().unwrap();
    assert_eq!(rows.len(), 12);
    for row in &rows[..11] {
        assert_eq!(row["installed"], false);
        assert_eq!(row["residency"], "cold");
    }
    let laya = check(
        &g,
        request("GET", "/v1/decisions/models/laya-typed-decisions"),
        200,
        "decision_model",
    );
    assert_eq!(laya, rows[0]);
    assert_eq!(laya["revision"], "dd079950600224fb459af2a0cb1d74e1e57ee9cf");
    assert_eq!(
        laya["variants"]["int8"],
        json!({"installed": false, "residency": "cold"})
    );
    let remote = check(
        &g,
        request("GET", "/v1/decisions/models/openai%2Fgpt-6-luna"),
        200,
        "decision_model",
    );
    assert_eq!(
        remote,
        json!({"model_ref": "openai/gpt-6-luna", "residency": "remote", "provider": "openai", "available": false})
    );
    refusal(
        &g,
        request("GET", "/v1/decisions/models/fake"),
        404,
        "unknown-model",
    );
    let decide = |b| body(request("POST", "/v1/systemone"), &b);
    assert_eq!(
        decision(
            &g,
            decide(json!({"state":"hello", "questions":{}})),
            400,
            "model-required"
        )["is_public"],
        true
    );
    decision(
        &g,
        decide(json!({"precision":null})),
        400,
        "invalid-request",
    );
    decision(
        &g,
        decide(json!({"model":"laya-typed-decisions", "questions":false})),
        409,
        "model-not-installed",
    );
    decision(
        &g,
        decide(json!({"model":"laya-typed-decisions", "precision":"int8"})),
        409,
        "model-not-installed",
    );
    decision(
        &g,
        decide(json!({"model":"gliner2.5-base", "precision":"int8"})),
        409,
        "unknown-artifact",
    );
    decision(
        &g,
        decide(json!({"model":"missing", "questions":false})),
        404,
        "unknown-model",
    );
    decision(
        &g,
        decide(json!({"model":"openai/next", "precision":"fp32"})),
        400,
        "invalid-request",
    );
    decision(
        &g,
        decide(json!({"model":"openai/next", "state":42, "questions":{}})),
        400,
        "invalid-request",
    );
    decision(
        &g,
        decide(
            json!({"model":"openai/next", "state":[], "questions":{"first":{"type":"noul","instructions":"hello"}}}),
        ),
        409,
        "provider-unavailable",
    );
    let empty = check(
        &g,
        decide(json!({"model":"openai/next", "state":[], "questions":{}})),
        200,
        "decision_answer",
    );
    assert_eq!(
        empty,
        json!({"model":"next","routing":{"model":"openai/next","model_ref":"openai/next","provider":"openai"},"answers":{},"usage":{"input_tokens":0,"output_tokens":0}})
    );
    let limit_body = request("POST", "/v1/systemone").with_body(vec![b' '; 131073]);
    assert_eq!(
        refusal(&g, limit_body, 413, "invalid-request")["reason"],
        "request-too-large"
    );
    let mut frames = VecDeque::from([vec![b' '; 131072], vec![b' ']]);
    let limited = request("POST", "/v1/systemone").with_body_chunks(move |_| {
        Poll::Ready(Some(Ok(frames
            .pop_front()
            .expect("limit must stop input polling"))))
    });
    refusal(&g, limited, 413, "invalid-request");
}

fn upload(data: &'static [u8]) -> Request {
    let mut chunks = data.chunks(2);
    header(
        request("POST", "/v1/decisions/models"),
        "x-content-sha256",
        &vis_codec::etag::sha256_hex(data),
    )
    .with_body_chunks(move |_| Poll::Ready(chunks.next().map(|bytes| Ok(bytes.to_vec()))))
}

#[test]
fn decisions_keep_import_alias_and_training_refusals() {
    let g = stub();
    refusal(
        &g,
        request("POST", "/v1/decisions/models"),
        400,
        "invalid-request",
    );
    refusal(
        &g,
        header(upload(b""), "content-length", "-1"),
        400,
        "invalid-request",
    );
    refusal(
        &g,
        header(upload(b""), "content-length", "6000000001"),
        413,
        "upload-too-large",
    );
    decision(&g, upload(b""), 400, "invalid-archive");
    decision(
        &g,
        header(upload(b"archive"), "content-length", "4"),
        400,
        "invalid-archive",
    );
    decision(
        &g,
        header(upload(b"archive"), "x-content-sha256", &"0".repeat(64)),
        400,
        "archive-checksum",
    );
    assert_eq!(
        decision(&g, upload(b"verified transport"), 503, "unavailable").get("is_public"),
        None
    );
    let alias = "/v1/decisions/aliases/pick-one";
    refusal(&g, request("GET", alias), 404, "unknown-model");
    refusal(
        &g,
        request("PUT", alias).with_body(vec![0; 8193]),
        413,
        "invalid-request",
    );
    decision(
        &g,
        body(
            request("PUT", alias),
            &json!({"model_ref":"laya-typed-decisions"}),
        ),
        400,
        "invalid-alias",
    );
    let immutable = format!("sha256-{}", "a".repeat(64));
    decision(
        &g,
        body(
            request("PUT", alias),
            &json!({"model_ref":immutable,"extra":true}),
        ),
        400,
        "invalid-request",
    );
    decision(
        &g,
        body(request("PUT", alias), &json!({"model_ref":immutable})),
        404,
        "unknown-model",
    );
    let train = "/v1/decisions/training/jobs";
    refusal(&g, request("POST", train), 400, "invalid-request");
    refusal(
        &g,
        request("POST", train).with_body(vec![0; 8193]),
        413,
        "invalid-request",
    );
    decision(
        &g,
        body(request("POST", train), &json!({})),
        400,
        "invalid-request",
    );
    decision(
        &g,
        body(
            request("POST", train),
            &json!({"train_data":"data.jsonl","eval_data":"eval.jsonl","training_config":"config.json","validation_policy":"policy.json"}),
        ),
        503,
        "training-unavailable",
    );
    for method in ["GET", "DELETE"] {
        refusal(
            &g,
            request(method, &format!("{train}/{JOB}")),
            404,
            "unknown-job",
        );
    }
}

#[derive(Default)]
struct Models {
    status: Cell<&'static str>,
    seen: RefCell<Vec<String>>,
}
impl Models {
    fn record(&self, call: &str) {
        self.seen.borrow_mut().push(call.into());
    }
}
fn row(dir: &str, done: bool) -> Value {
    json!({"id":"job","direction":dir,"engine":"fake","phase": if done {"done"} else {"queued"}, "is_done": done})
}
struct Updates(VecDeque<Value>);
impl Stream for Updates {
    type Item = Value;
    fn poll_next(mut self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Option<Value>> {
        Poll::Ready(self.0.pop_front())
    }
}
impl Inference for Models {
    fn speech_catalog(&self, _: Direction) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async {
            Ok(SpeechCatalog {
                selected: Some("fake".into()),
                engines: vec![
                    SpeechEngine {
                        id: "fixed".into(),
                        label: "Fixed".into(),
                        voice_import: false,
                    },
                    SpeechEngine {
                        id: "fake".into(),
                        label: "Scripted".into(),
                        voice_import: true,
                    },
                ],
            })
        })
    }
    fn speech_readiness(&self, model: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            self.record(&format!("read:{:?}:{}", model.direction, model.engine));
            Ok(json!({"status":self.status.get()}))
        })
    }
    fn prepare(&self, model: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            self.record(&format!(
                "prepare:{:?}:{}",
                model.voice.as_deref(),
                model.license_accepted
            ));
            Ok(json!({"status":"downloading","phase":"transfer","progress":0.0}))
        })
    }
    fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            self.record("submit");
            match work {
                SpeechBatch::Transcribe {
                    engine,
                    wav,
                    preserve_audio,
                } => {
                    assert!(!preserve_audio);
                    assert_eq!(engine, "fake");
                    assert_eq!(wav.len(), 44);
                    Ok(row("transcribe", false))
                }
                SpeechBatch::Synthesize(work) => {
                    assert!(work.text.encode_utf16().count() > 280);
                    Ok(row("synthesize", false))
                }
            }
        })
    }
    fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
        Box::pin(async move {
            assert_eq!(work.engine, "fake");
            assert_eq!(work.seed, Some(21));
            assert!(matches!(
                work.language.as_deref(),
                None | Some("pl" | "pt-br")
            ));
            self.record("synthesize");
            Ok(Audio {
                bytes: b"scripted".to_vec(),
                media_type: None,
            })
        })
    }
    fn speech_job(&self, id: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            Ok(match id.as_str() {
                "speech-job" => Some(row("synthesize", false)),
                "voice-job" => Some(row("transcribe", false)),
                _ => None,
            })
        })
    }
    fn forget_speech_job(&self, id: String) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            self.record(&format!("forget:{id}"));
            Ok(())
        })
    }
    fn job_updates(&self, id: String) -> ApiFuture<'_, JobUpdates> {
        Box::pin(async move {
            assert_eq!(id, "voice-job");
            let stream: JobUpdates = Box::pin(Updates(VecDeque::from([
                row("transcribe", false),
                row("transcribe", true),
                json!(null),
            ])));
            Ok(stream)
        })
    }
    fn voices(&self, _: String) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async { Ok(vec![json!({"id":"pocket","label":"Pocket"})]) })
    }
    fn import_voice(&self, engine: String, clip: VoiceClip) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(engine, "fake");
            assert_eq!(clip.name.as_deref(), Some("Example"));
            assert_eq!(clip.bytes, b"clip");
            Ok(json!({"id":"pocket","label":"Example"}))
        })
    }
    fn update_voice(&self, _: String, id: String, changes: Value) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            assert_eq!(changes, json!({"name":"New"}));
            Ok(Some(json!({"id":id,"label":"New"})))
        })
    }
    fn forget_voice(&self, _: String, id: String) -> ApiFuture<'_, bool> {
        Box::pin(async move { Ok(id == "pocket") })
    }
    fn decision_residency(&self, _: String, _: Precision) -> ApiFuture<'_, Residency> {
        Box::pin(async {
            Ok(Residency {
                installed: true,
                ..Default::default()
            })
        })
    }
    fn decide(&self, work: LocalDecision) -> DecisionFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(work.model_id, "laya-typed-decisions");
            assert_eq!(work.precision, Precision::Fp32);
            assert_eq!(work.input.questions[0].id, "check");
            self.record("decision");
            if work.input.state == "shutdown" {
                return Err(DecisionRefusal::Unavailable(
                    "Decision model cache is stopping".into(),
                ));
            }
            Err(DecisionRefusal::InputTooLong {
                input_tokens: 300,
                max_input_tokens: 256,
            })
        })
    }
    fn live_readiness(&self) -> ApiFuture<'_, LiveReadiness> {
        Box::pin(async {
            Ok(LiveReadiness {
                asr: true,
                tts: Some("supertonic-local"),
            })
        })
    }
}

#[test]
fn installed_batch_uses_readiness_prepare_job_and_voice_ports() {
    let models = Rc::new(Models {
        status: Cell::new("absent"),
        ..Default::default()
    });
    let g = gateway(
        Services {
            inference: Some(models.clone()),
            ..Default::default()
        },
        false,
    )
    .0;
    let caps = check(&g, request("GET", "/v1/capabilities"), 200, "capabilities");
    assert_eq!(caps["features"]["voice"]["selected"], "fake");
    assert_eq!(
        caps["features"]["speech"]["engines"][0]["voices"][0]["id"],
        "pocket"
    );
    assert_eq!(
        models.seen.borrow().as_slice(),
        ["read:Transcribe:fake", "read:Synthesize:fake"]
    );
    let state = check(&g, request("GET", "/v1/voice/model"), 200, "voice_model");
    assert_eq!(state, json!({"engine":"fake","status":"absent"}));
    let state = check(
        &g,
        request(
            "POST",
            "/v1/speech/model?voice_id=pocket&is_license_accepted=true",
        ),
        200,
        "voice_model",
    );
    assert_eq!(state["status"], "downloading");
    // An engine whose own assets are opt-in accepts its terms without naming a voice.
    check(
        &g,
        request("POST", "/v1/speech/model?is_license_accepted=true"),
        200,
        "voice_model",
    );
    // Naming a voice or an engine accepts nothing on its own.
    check(
        &g,
        request("POST", "/v1/speech/model?voice_id=pocket"),
        200,
        "voice_model",
    );
    let prepares = {
        let seen = models.seen.borrow();
        seen[seen.len() - 3..].to_vec()
    };
    assert_eq!(
        prepares,
        [
            "prepare:Some(\"pocket\"):true",
            "prepare:None:true",
            "prepare:Some(\"pocket\"):false"
        ]
    );
    let expect_audio = request("POST", "/v1/voice").with_body_reader(Box::pin(async {
        panic!("not ready");
    }));
    assert_eq!(
        refusal(&g, expect_audio, 425, "engine-not-ready")["model"],
        json!({"status":"absent"})
    );
    let post = |text: &str, seed| {
        body(
            request("POST", "/v1/speech"),
            &json!({"text":text, "seed":seed}),
        )
    };
    refusal(&g, post("", 2), 400, "invalid-request");
    refusal(&g, post("hello", -1), 400, "invalid-request");
    refusal(&g, post(&"x".repeat(20001), 21), 413, "text-too-long");
    refusal(&g, post("hello", 21), 425, "engine-not-ready");
    models.status.set("ready");
    refusal(
        &g,
        request("POST", "/v1/voice").with_body(b"not wav".to_vec()),
        400,
        "invalid-audio",
    );
    let mut wav = vec![0; 44];
    wav[..4].copy_from_slice(b"RIFF");
    wav[8..12].copy_from_slice(b"WAVE");
    check(
        &g,
        request("POST", "/v1/voice").with_body(wav),
        202,
        "voice_job",
    );
    let inline = ready(g.handle(post(&"😀".repeat(140), 21)));
    assert_eq!(inline.status, 200);
    assert_eq!(inline.headers.get("content-type"), Some("audio/wav"));
    assert_eq!(inline.headers.get("content-length"), Some("8"));
    assert_eq!(inline.headers.get("cache-control"), Some("no-store"));
    assert!(matches!(inline.body, Body::Bytes(b) if b == b"scripted"));
    for text in ["a".repeat(281), "😀".repeat(10_000)] {
        check(&g, post(&text, 21), 202, "voice_job");
    }
    refusal(&g, post(&"😀".repeat(10_001), 21), 413, "text-too-long");
    let spoken = |language: Value| {
        body(
            request("POST", "/v1/speech"),
            &json!({"text":"cześć", "seed":21, "language":language}),
        )
    };
    for language in [json!("pl"), json!("pt-br"), json!("auto"), Value::Null] {
        assert_eq!(ready(g.handle(spoken(language))).status, 200);
    }
    for language in [json!("EN"), json!("pl_PL"), json!("polish"), json!(5)] {
        refusal(&g, spoken(language), 400, "invalid-request");
    }

    let unknown = refusal(
        &g,
        request("POST", "/v1/voice?engine=other"),
        400,
        "unknown-engine",
    );
    assert_eq!(unknown["engines"][0], json!({"id":"fixed","label":"Fixed"}));
    assert_eq!(unknown["engines"][1]["is_voice_import"], true);
    refusal(
        &g,
        request("DELETE", "/v1/speech/jobs/voice-job"),
        404,
        "job-not-found",
    );
    check(
        &g,
        request("DELETE", "/v1/speech/jobs/speech-job"),
        200,
        "forgotten",
    );
    assert!(
        models
            .seen
            .borrow()
            .iter()
            .any(|entry| entry == "forget:speech-job")
    );
    assert!(
        !models
            .seen
            .borrow()
            .iter()
            .any(|entry| entry == "forget:voice-job")
    );
    let waiting = check(
        &g,
        request("GET", "/v1/speech/jobs/speech-job/audio"),
        425,
        "speech_audio_not_ready",
    );
    assert_eq!(
        waiting["error"]["message"],
        "the speech synthesis job has no audio yet"
    );
    let response = ready(g.handle(request("GET", "/v1/voice/jobs/voice-job/events")));
    assert_eq!(response.status, 200);
    assert_eq!(
        response.headers.get("content-type"),
        Some("text/event-stream")
    );
    let Body::Stream(mut stream) = response.body else {
        panic!("expected a job stream");
    };
    for is_done in [false, true] {
        let data = ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).unwrap();
        let frame = String::from_utf8(data).unwrap();
        let payload = frame
            .strip_prefix("event: voice.job\ndata: ")
            .unwrap()
            .trim();
        let payload: Value = serde_json::from_str(payload).unwrap();
        assert_schema("gateway", "job_event_payload", &payload);
        assert_eq!(payload["is_done"], is_done);
    }
    assert!(ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).is_none());

    check(
        &g,
        request("GET", "/v1/speech/voices"),
        200,
        "speech_voices",
    );
    refusal(
        &g,
        request("POST", "/v1/speech/voices?engine=fixed"),
        409,
        "voice-import-unsupported",
    );
    check(
        &g,
        request("POST", "/v1/speech/voices?name=Example").with_body(b"clip".to_vec()),
        201,
        "speech_voice",
    );
    refusal(
        &g,
        body(request("PATCH", "/v1/speech/voices/pocket"), &json!({})),
        400,
        "invalid-request",
    );
    check(
        &g,
        body(
            request("PATCH", "/v1/speech/voices/pocket"),
            &json!({"name":"New"}),
        ),
        200,
        "speech_voice",
    );
    check(
        &g,
        request("DELETE", "/v1/speech/voices/pocket"),
        200,
        "forgotten",
    );
    refusal(
        &g,
        request("GET", "/v1/speech/voices/pocket/sample"),
        404,
        "sample-not-found",
    );
}

#[derive(Default)]
struct Media {
    caps: RefCell<Value>,
    claimed: Cell<bool>,
    closed: Cell<bool>,
}

fn voice_state() -> Value {
    json!({"voice_session_id":VID,"capture_generation":0,"output_epoch":0,
        "capture":"off","utterance":"idle","agent":"idle","output":"idle"})
}

impl VoiceMedia for Media {
    fn start(&self, req: LiveStart) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(req.origin.as_deref(), Some("https://companion.example"));
            assert_eq!(req.session, SID);
            assert!(req.readiness.asr && req.readiness.tts.is_some());
            let caps = self.caps.borrow();
            Ok(
                json!({"voice_session_id": VID, "client_id": req.body["client_id"],
                "media_path": scoped(&format!("voice/live/{VID}/media")), "ticket":"test-ticket",
                "state": voice_state(), "limits": caps["limits"], "capabilities": *caps}),
            )
        })
    }
    fn snapshot(&self, sid: String, vid: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            Ok((sid == SID && vid == VID && !self.closed.get())
                .then(|| json!({"state":voice_state(),"receipts":[]})))
        })
    }
    fn close(&self, sid: String, vid: String) -> ApiFuture<'_, bool> {
        Box::pin(async move { Ok(sid == SID && vid == VID && !self.closed.replace(true)) })
    }
    fn claim(&self, req: VoiceTicket) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            Ok(req.session == SID
                && req.voice == VID
                && req.origin.as_deref() == Some("https://companion.example")
                && req.ticket == "test-ticket"
                && !self.closed.get()
                && !self.claimed.replace(true))
        })
    }
}

#[test]
fn live_host_can_claim_a_scoped_ticket_before_bearer_auth() {
    let media = Rc::new(Media::default());
    let g = gateway(
        Services {
            inference: Some(Rc::new(Models::default())),
            voice_media: Some(media.clone()),
            store: Rc::new(StoredSession { archived: false }),
            ..Default::default()
        },
        true,
    )
    .0;
    let auth = |r| header(r, "Authorization", "Bearer token");
    let origin = |r| header(r, "Origin", "https://companion.example");
    let path = scoped(&format!("voice/live/{VID}"));
    let media_path = path.clone() + "/media";
    let caps = check(
        &g,
        auth(request("GET", "/v1/voice/live/capabilities")),
        200,
        "voice_live_capabilities",
    );
    assert_eq!(caps["available"], true);
    *media.caps.borrow_mut() = caps;
    let start = ready(g.handle(auth(origin(body(
        request("POST", &scoped("voice/live")),
        &live_start(),
    )))));
    assert_eq!(start.headers.get("Cache-Control"), Some("no-store"));
    assert_eq!(
        data(start, 201, "voice_live_start")["media_path"],
        media_path
    );
    refusal(
        &g,
        upgrade(&media_path, "test-ticket"),
        401,
        "invalid-voice-ticket",
    );
    refusal(
        &g,
        auth(origin(upgrade(&media_path, "wrong-ticket"))),
        401,
        "invalid-voice-ticket",
    );
    let response = ready(g.handle(origin(upgrade(&media_path, "test-ticket"))));
    assert_eq!(response.status, 101);
    assert_eq!(
        response.headers.get("sec-websocket-protocol"),
        Some("vis-voice.v1")
    );
    assert_eq!(response.headers.get("cache-control"), Some("no-store"));
    assert!(matches!(response.body, Body::Empty));
    refusal(
        &g,
        origin(upgrade(&media_path, "test-ticket")),
        401,
        "invalid-voice-ticket",
    );
    check(&g, auth(request("GET", &path)), 200, "voice_live_snapshot");
    check(&g, auth(request("DELETE", &path)), 200, "voice_live_closed");
    refusal(&g, auth(request("GET", &path)), 404, "voice-not-found");
}

struct Remote;
impl DecisionProvider for Remote {
    fn available(&self) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(true) })
    }
    fn decide(&self, req: DecisionInput) -> DecisionFuture<'_, Value> {
        Box::pin(async move {
            assert_eq!(req.model, "openai/scripted");
            assert_eq!(req.state_text, r#"{"z": 1, "a": [2, "é"]}"#);
            assert_eq!(
                req.questions
                    .iter()
                    .map(|q| q.id.as_str())
                    .collect::<Vec<_>>(),
                ["second", "first"]
            );
            assert_eq!(
                req.questions[0].instructions,
                r#"{"ask": "words", "number": 1}"#
            );
            assert_eq!(
                req.questions[0]
                    .criteria
                    .as_object()
                    .unwrap()
                    .keys()
                    .collect::<Vec<_>>(),
                ["yes", "no"]
            );
            Ok(
                json!({"model":"scripted", "routing":{"model":req.model,"model_ref":req.model,"provider":"openai"},
                "answers":{"second":{"type":"choice","choice":"yes"},"first":{"type":"noul","noul":1.0}}}),
            )
        })
    }
}

#[test]
fn decision_ports_keep_order_and_typed_local_refusals() {
    let models = Rc::new(Models::default());
    let g = gateway(
        Services {
            inference: Some(models.clone()),
            decision_provider: Some(Rc::new(Remote)),
            ..Default::default()
        },
        false,
    )
    .0;
    let decide = |b| body(request("POST", "/v1/systemone"), &b);
    let remote = check(
        &g,
        decide(
            json!({"model":"openai/scripted", "state":{"z":1,"a":[2,"é"]}, "questions":{
                "second":{"type":"choice","instructions":{"ask":"words","number":1},"criteria":{"yes":"go","no":"stop"}},
                "first":{"type":"noul","instructions":"Decide"}
            }}),
        ),
        200,
        "decision_answer",
    );
    assert_eq!(remote["answers"]["second"]["choice"], "yes");
    let catalog = check(
        &g,
        request("GET", "/v1/decisions/models"),
        200,
        "decision_models",
    );
    assert_eq!(catalog["models"][11]["available"], true);
    let local = |state: &str| {
        decide(json!({"model":"laya-typed-decisions","state":state,
        "questions":{"check":{"type":"score","criteria":["off","on"], "instructions":"Judge the state"}}}))
    };
    decision(&g, local("shutdown"), 503, "unavailable");
    let long = refusal(&g, local("too large"), 400, "input-too-long");
    assert_eq!(long["is_public"], true);
    assert_eq!(long["input_tokens"], 300);
    assert_eq!(long["max_input_tokens"], 256);
    let empty = check(
        &g,
        decide(
            json!({"model":"laya-typed-decisions","precision":"int8","state":"ready","questions":{}}),
        ),
        200,
        "decision_answer",
    );
    assert_eq!(empty["routing"]["precision"], "int8");
    assert_eq!(empty["model"], "laya-rl-agent");
    assert_eq!(models.seen.borrow().as_slice(), ["decision", "decision"]);
}

struct Registry {
    active: RefCell<Option<String>>,
}
impl DecisionRegistry for Registry {
    fn alias(&self, name: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            Ok(self
                .active
                .borrow()
                .as_ref()
                .map(|model| json!({"alias":name,"model_ref":model})))
        })
    }
    fn activate(
        &self,
        alias: String,
        model_ref: String,
        expected: Option<String>,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            if expected != *self.active.borrow() {
                return Err(DecisionRefusal::AliasConflict.into());
            }
            *self.active.borrow_mut() = Some(model_ref.clone());
            Ok(Some(json!({"alias":alias, "model_ref":model_ref})))
        })
    }
    fn training_start(&self, req: Value) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            assert_eq!(req["train_data"], "data.jsonl");
            Ok(Some(json!({"job_id": JOB, "status":"running"})))
        })
    }
    fn training_job(&self, id: String, cancel: bool) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            Ok(Some(
                json!({"job_id":id,"status": if cancel {"cancelling"} else {"running"}}),
            ))
        })
    }
    fn import(
        &self,
        mut upload: DecisionUpload,
        backend: Option<Rc<dyn Inference>>,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let mut input = Vec::new();
            while let Some(bytes) = upload.read().await? {
                input.extend(bytes);
            }
            assert_eq!(input, b"small fixture");
            assert!(backend.is_some());
            Ok(json!({"model_ref":format!("sha256-{}", upload.sha256())}))
        })
    }
}

#[test]
fn decision_registry_port_keeps_alias_cas_upload_and_job_statuses() {
    let g = gateway(
        Services {
            inference: Some(Rc::new(Models::default())),
            decision_registry: Some(Rc::new(Registry {
                active: RefCell::new(None),
            })),
            ..Default::default()
        },
        false,
    )
    .0;
    let model = check(&g, upload(b"small fixture"), 201, "decision_model");
    let name = "/v1/decisions/aliases/local-model";
    let set = || {
        body(
            request("PUT", name),
            &json!({"model_ref":model["model_ref"]}),
        )
    };
    check(&g, set(), 200, "decision_alias");
    decision(&g, set(), 409, "alias-conflict");
    let read = check(&g, request("GET", name), 200, "decision_alias");
    assert_eq!(read["model_ref"], model["model_ref"]);
    let jobs = "/v1/decisions/training/jobs";
    check(
        &g,
        body(
            request("POST", jobs),
            &json!({"train_data":"data.jsonl","eval_data":"eval.jsonl","training_config":"config.json","validation_policy":"policy.json"}),
        ),
        202,
        "decision_job",
    );
    let job = format!("{jobs}/{JOB}");
    check(&g, request("GET", &job), 200, "decision_job");
    let cancel = check(&g, request("DELETE", &job), 202, "decision_job");
    assert_eq!(cancel["status"], "cancelling");
}
