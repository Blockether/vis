//! Inference route cases for the gateway, the voice transport and the decisions.
//! All inputs are local and no weights are required.

use futures_core::Stream;
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    pin::Pin,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll},
};
use vis_codec::lock::Lock;
use vis_contract::{
    decisions::DecisionAnswer,
    generation::{Generation, GenerationModels},
    voice::{
        SpeechDirection, SpeechJob, SpeechModelState, SpeechModelStatus, SpeechPhase, SpeechVoice,
        VoiceEdit, VoiceLiveStart,
    },
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request, Response,
    ports::{
        Audio, DecisionFuture, DecisionRefusal, Inference, JobUpdates, LiveReadiness,
        LocalDecision, LocalGeneration, Precision, QuestionKind, Readiness, Residency, SpeechBatch,
        SpeechCatalog, SpeechEngine, SpeechModel, SpeechWork, VoiceClip,
    },
    services::{ApiFuture, LiveKind, LiveStart, Services, VoiceMedia, VoiceTicket},
    store::{ArchiveFilter, SessionFacts, SessionRecord, Space, SpaceColor, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_testkit::assert_schema;

const SID: &str = "00000000-0000-4000-8000-000000000022";
const VID: &str = "00000000-0000-4000-8000-000000000033";
const CLIENT: &str = "00000000-0000-4000-8000-000000000044";

fn typed<T: serde::de::DeserializeOwned>(answer: Value) -> T {
    serde_json::from_value(answer).unwrap()
}

struct StoredSession {
    archived: bool,
}
impl Store for StoredSession {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: SessionRecord {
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
                    space_ids: self.archived.then(|| "group".into()).into_iter().collect(),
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
                project_epoch: 0,
                team: vis_contract::agents::TeamCounts::default(),
            }))
        })
    }

    fn space_list(&self, _: Option<String>, _: ArchiveFilter) -> StoreFuture<'_, Vec<Space>> {
        Box::pin(async move {
            Ok(Vec::from_iter(self.archived.then(|| Space {
                id: "group".into(),
                owner_id: "local".into(),
                name: "Archived".into(),
                color: SpaceColor::Blue,
                active_at: 0,
                created_at: 0,
                archived_at: Some(1),
                session_count: 1,
            })))
        })
    }
}

fn gateway(services: Services, auth: bool) -> (Gateway, Arc<ManualClock>) {
    let clock = Arc::new(ManualClock::default());
    let g = Gateway::with_services(
        Config {
            token: "token".into(),
            version: Some("dev".into()),
            force_token: auth,
            ..Config::default()
        },
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        services,
    );
    (g, clock)
}

fn stub() -> Gateway {
    gateway(
        Services {
            store: Arc::new(StoredSession { archived: false }),
            ..Default::default()
        },
        false,
    )
    .0
}

fn request(method: &str, path: &str) -> Request {
    header(Request::new(method, path), "x-vis-protocol", "26")
}

fn header(mut req: Request, key: &str, val: &str) -> Request {
    req.headers.insert_named(key, val.to_owned());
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
                {"id": "pokka-local", "label": "Pokka (local)"}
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
        ("speech", "pokka-local"),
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
    assert_eq!(voices["engine"]["id"], "pokka-local");
    let rows = voices["voices"].as_array().unwrap();
    assert!(
        rows.iter()
            .all(|voice| voice["model"]["status"] == "absent")
    );
    assert!(rows.iter().any(|voice| voice["id"] == "pl"));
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
            store: Arc::new(StoredSession { archived: false }),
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
    assert!(blocked.headers.get(Header::LeaseUnknown).is_none());
    assert_eq!(
        data(blocked, 401, "error_response")["error"]["type"],
        "unauthorized"
    );
    let invalid_ticket = ready(g.handle(stale(upgrade(&media, "bad"))));
    assert!(invalid_ticket.headers.get(Header::LeaseUnknown).is_none());
    assert_eq!(
        data(invalid_ticket, 401, "error_response")["error"]["type"],
        "invalid-voice-ticket"
    );
    let starting = ready(g.handle(stale(auth(body(request("POST", &start), &live_start())))));
    assert_eq!(starting.headers.get(Header::LeaseUnknown), Some(CLIENT));
    assert_eq!(
        data(starting, 503, "error_response")["error"]["type"],
        "store-starting"
    );
    g.set_readiness(Readiness::Ready);
    refusal(
        &g,
        auth(body(request("POST", &start), &json!({"extra": true}))),
        400,
        "invalid-request",
    );
    // The fields of a start without their names are not a start.
    refusal(
        &g,
        auth(body(
            request("POST", &start),
            &json!([1, CLIENT, "en", "local_speech", true]),
        )),
        400,
        "invalid-request",
    );
    // A provider engine needs the provider privacy, and the gateway must offer it.
    let mut provider = live_start();
    provider["asr_engine"] = json!("openai-codex/transcribe");
    refusal(
        &g,
        auth(body(request("POST", &start), &provider)),
        400,
        "invalid-request",
    );
    provider["privacy"] = json!("provider_speech");
    assert_schema("voice", "start", &provider);
    provider["tts_engine"] = json!("openai/unknown");
    refusal(
        &g,
        auth(body(request("POST", &start), &provider)),
        425,
        "engines_not_ready",
    );
    for language in ["EN", "pl_PL", "english", "pl-pl-x"] {
        let mut wrong = live_start();
        wrong["language"] = json!(language);
        refusal(
            &g,
            auth(body(request("POST", &start), &wrong)),
            400,
            "invalid-request",
        );
    }
    refusal(
        &g,
        auth(body(request("POST", &start), &live_start())),
        425,
        "engines_not_ready",
    );
    let mut misspelt = live_start();
    misspelt["client-id"] = json!(CLIENT);
    refusal(
        &g,
        auth(body(request("POST", &start), &misspelt)),
        400,
        "invalid-request",
    );
    let caps = check(&g, caps, 200, "voice_live_capabilities");
    assert_eq!(
        caps["reason"],
        "Install GigaAM with FireRedVAD for live speech recognition."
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
            store: Arc::new(StoredSession { archived: true }),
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

fn generation_wav(rate: u32, channels: u16, frames: u32) -> Vec<u8> {
    let size = frames * u32::from(channels);
    let mut wav = b"RIFF".to_vec();
    wav.extend((36 + size).to_le_bytes());
    wav.extend(b"WAVEfmt \x10\0\0\0\x01\0");
    wav.extend(channels.to_le_bytes());
    wav.extend(rate.to_le_bytes());
    wav.extend((rate * u32::from(channels)).to_le_bytes());
    wav.extend(channels.to_le_bytes());
    wav.extend(b"\x08\0data");
    wav.extend(size.to_le_bytes());
    wav.resize(44 + usize::try_from(size).unwrap(), 128);
    wav
}

#[test]
fn generation_dispatches_validated_requests_and_lists_models() {
    #[derive(Default)]
    struct Generator(Lock<Vec<LocalGeneration>>);
    impl Inference for Generator {
        fn generation_models(&self) -> ApiFuture<'_, GenerationModels> {
            Box::pin(async {
                Ok(typed(json!({
                    "models":[
                        {"id":"test_1-a","projector":true,"backend":"llama.cpp","available":true},
                        {"id":"other","projector":false,"backend":"mlx","available":false}
                    ],
                    "backends":[
                        {"id":"llama.cpp","available":true,"media":false,"devices":["cpu"],"reason":null},
                        {"id":"mlx","available":false,"media":false,"devices":[],"reason":"Not installed"}
                    ]
                })))
            })
        }
        fn generate(&self, input: LocalGeneration) -> ApiFuture<'_, Generation> {
            self.0.lock().push(input);
            Box::pin(async {
                Ok(typed(
                    json!({"text":"hello","prompt_tokens":12,"generated_tokens":1}),
                ))
            })
        }
    }
    refusal(
        &gateway(Services::default(), false).0,
        request("GET", "/v1/generate/models"),
        503,
        "engine-unavailable",
    );
    let generator = Arc::new(Generator::default());
    let g = gateway(
        Services {
            inference: Some(generator.clone()),
            ..Default::default()
        },
        false,
    )
    .0;
    let catalog = check(
        &g,
        request("GET", "/v1/generate/models"),
        200,
        "generation_models",
    );
    assert_eq!(catalog["models"][0]["id"], "test_1-a");
    assert_eq!(catalog["models"][1]["available"], false);
    assert_eq!(catalog["backends"][1]["reason"], "Not installed");
    let post = |v: &Value| body(request("POST", "/v1/generate"), v);
    use vis_contract::base64::{base64_decode, base64_encode};
    let url = |mime: &str, bytes: &[u8]| format!("data:{mime};base64,{}", base64_encode(bytes));
    let png_bytes = base64_decode("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAAAAAA6fptVAAAACklEQVR42mNgAAAAAgAB5Sfe/AAAAABJRU5ErkJggg==").unwrap();
    let jpeg_bytes = base64_decode("/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAgGBgcGBQgHBwcJCQgKDBQNDAsLDBkSEw8UHRofHh0aHBwgJC4nICIsIxwcKDcpLDAxNDQ0Hyc5PTgyPC4zNDL/wAALCAABAAEBAREA/8QAFAABAAAAAAAAAAAAAAAAAAAACP/EABQQAQAAAAAAAAAAAAAAAAAAAAD/2gAIAQEAAD8AP7//2Q==").unwrap();
    let wav_bytes = generation_wav(16000, 1, 16);
    let png = url("image/png", &png_bytes);
    let jpeg = url("image/jpeg", &jpeg_bytes);
    let wav = url("audio/wav", &wav_bytes);
    let mut large = png_bytes.clone();
    large[16..24].copy_from_slice(&[0, 0, 16, 0, 0, 0, 16, 0]); // 4096 × 4096
    let mut wide = jpeg_bytes.clone();
    wide[96..98].copy_from_slice(&8193_u16.to_be_bytes());
    let base = json!({"model":"test_1-a","prompt":"Hi"});
    for patch in [
        json!({"model":"../bad"}),
        json!({"model":"é"}),
        json!({"model":"a".repeat(65)}),
        json!({"path":"foo"}),
        json!({"backend":"mlx"}),
        json!({"device":"metal"}),
        json!({"prompt":" "}),
        json!({"prompt":"a\0"}),
        json!({"prompt":"é".repeat(32769)}),
        json!({"max_tokens":0}),
        json!({"max_tokens":2049}),
        json!({"max_tokens":1.5}),
        json!({"temperature":-1}),
        json!({"temperature":2.1}),
        json!({"images":[png,png,png,png,png]}),
        json!({"images":["data:image/png;base64,iVBORw0KGgo="]}),
        json!({"images":["data:image/jpeg;base64,/9j/"]}),
        json!({"images":[url("image/png", &large), jpeg]}),
        json!({"images":[url("image/jpeg", &wide)]}),
        json!({"audio":"data:audio/wav;base64,UklGRgAAAABXQVZF"}),
        json!({"audio":url("audio/wav", &generation_wav(16000, 3, 2))}),
        json!({"audio":url("audio/wav", &generation_wav(8000, 1, 480002))}),
        json!({"audio":url("audio/wav", &generation_wav(96000, 1, 2880002))}),
        json!({"images":[wav]}),
        json!({"audio":png}),
        json!({"audio":wav,"images":[png]}),
    ] {
        let mut row = base.clone();
        row.as_object_mut()
            .unwrap()
            .extend(patch.as_object().unwrap().clone());
        refusal(&g, post(&row), 400, "invalid-request");
    }
    refusal(
        &g,
        request("POST", "/v1/generate").with_body(vec![0; 8 * 1024 * 1024 + 1]),
        413,
        "invalid-request",
    );
    assert!(generator.0.lock().is_empty());
    for row in [
        base,
        json!({"model":"test_1-a","prompt":"Hi","images":[png,jpeg],"temperature":2,"max_tokens":2048}),
        json!({"model":"test_1-a","prompt":"Hi","audio":wav}),
    ] {
        assert_schema("gateway", "generation_request", &row);
        assert_eq!(
            check(&g, post(&row), 200, "generation_answer")["text"],
            "hello"
        );
        let input = generator.0.lock().pop().unwrap();
        assert_eq!(input.model, "test_1-a");
        assert_eq!(input.prompt, "Hi");
        assert_eq!(input.audio, row.get("audio").is_some());
        if row.get("images").is_some() {
            assert_eq!(input.max_tokens, 2048);
            assert_eq!(input.temperature.to_bits(), 2.0_f32.to_bits());
            assert_eq!(input.media, [png_bytes.clone(), jpeg_bytes.clone()]);
        } else {
            assert_eq!(input.max_tokens, 256);
            assert_eq!(input.temperature.to_bits(), 0.0_f32.to_bits());
            if input.audio {
                assert_eq!(input.media, std::slice::from_ref(&wav_bytes));
            } else {
                assert!(input.media.is_empty());
            }
        }
    }
}

#[test]
fn decisions_expose_only_local_models_and_validate_before_dispatch() {
    let g = stub();
    let list = check(
        &g,
        request("GET", "/v1/decisions/models"),
        200,
        "decision_models",
    );
    let expected: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/gateway-answers.json"
    ))
    .unwrap();
    assert_eq!(list, expected["answers"]["GET /v1/decisions/models"]);
    let rows = list["models"].as_array().unwrap();
    assert_eq!(rows.len(), 3);
    let edge = check(
        &g,
        request("GET", "/v1/decisions/models/d3-edge"),
        200,
        "decision_model",
    );
    assert_eq!(edge, rows[0]);
    assert_eq!(edge["revision"], "e59a4bd76e00c243e08f01182f55fd1893142d95");
    assert_eq!(
        edge["variants"]["int8"],
        json!({"installed": false, "residency": "cold"})
    );

    let decide = |b| body(request("POST", "/v1/systemone"), &b);
    for value in [
        json!({"precision":"fp32","state":"ready","questions":{}}),
        json!({"state":"ready","questions":{},"task":"intent"}),
        json!({"state":"ready","task":"routing"}),
        json!({"state":null,"task":"intent"}),
        json!({"task":"intent"}),
        json!({"state":"ready","task":"intent","images":[]}),
        json!({"state":"ready","task":"intent","files":[]}),
        json!({"state":"ready","task":"intent","images":["data:image/png;base64,/9j/"]}),
        json!({"state":"ready","task":"intent","files":["data:audio/wav;base64,UklGRgAAAABXQVZF"]}),
        json!({"state":"ready","questions":{"q":{"type":"score","instructions":"Rate","criteria":["one"]}}}),
        json!({"state":"ready","questions":{"q":{"type":"score","instructions":"Rate","criteria":["low",42]}}}),
        json!({"state":"ready","questions":{"q":{"type":"choice","instructions":"Choose","criteria":{"option":{}}}}}),
        json!({"state":"ready","questions":{"q":{"type":"noul","instructions":"Choose","criteria":{"yes":"yes","no":"no"}}}}),
        json!({"state":"ready","questions":{"q":{"type":"noul","instructions":"Choose","criteria":["Yes","No"]}}}),
        json!({"state":"ready","questions":{"q":{"type":"noul","instructions":"Choose","criteria":{"true":"Yes","false":"No","other":"Maybe"}}}}),
        json!({"state":"ready","questions":{"q":{"type":"noul","instructions":null}}}),
        json!({"state":"ready","questions":{"q":{"type":"noul"}}}),
        json!({"state":"ready","task":"relevance","criteria":["relevant"]}),
    ] {
        decision(&g, decide(value), 400, "invalid-request");
    }
    decision(
        &g,
        decide(
            json!({"state":null,"task":"intent","images":["data:image/png;base64,iVBORw0KGgo="]}),
        ),
        409,
        "model-not-installed",
    );
    for model in ["d1-omni-600M", "d1-3B"] {
        decision(
            &g,
            request("POST", &format!("/v1/decisions/models/{model}/load")),
            409,
            "license-required",
        );
        decision(
            &g,
            decide(json!({"model":model,"state":"ready","task":"intent"})),
            409,
            "model-not-installed",
        );
    }
    for model in ["unregistered", "other"] {
        decision(
            &g,
            request("GET", &format!("/v1/decisions/models/{model}")),
            404,
            "unknown-model",
        );
        decision(
            &g,
            decide(json!({"model":model,"state":"ready","questions":{}})),
            404,
            "unknown-model",
        );
    }
    decision(
        &g,
        decide(json!({"state":"ready","task":"intent"})),
        409,
        "model-not-installed",
    );
}

#[test]
fn decision_questions_reject_unknown_fields() {
    let g = stub();
    let decide = |question| {
        body(
            request("POST", "/v1/systemone"),
            &json!({"state":"ready","questions":{"q":question}}),
        )
    };
    for mut question in [
        json!({"type":"choice","instructions":{"tone":"direct"},"criteria":{"yes":"Yes"}}),
        json!({"type":"choice","instructions":false,"criteria":["yes"]}),
        json!({"type":"score","instructions":"Rate","criteria":["low","high"]}),
        json!({"type":"noul","instructions":"Choose"}),
        json!({"type":"noul","instructions":"Choose","criteria":null}),
        json!({"type":"noul","instructions":"Choose","criteria":{"true":"Yes","false":"No"}}),
    ] {
        assert_schema(
            "gateway",
            "decision_request",
            &json!({"state":"ready","questions":{"q":question}}),
        );
        decision(&g, decide(question.clone()), 409, "model-not-installed");
        question
            .as_object_mut()
            .unwrap()
            .insert("extra".into(), Value::Null);
        decision(&g, decide(question), 400, "invalid-request");
    }
}

struct Models {
    status: Lock<SpeechModelStatus>,
    seen: Lock<Vec<String>>,
}
impl Default for Models {
    fn default() -> Self {
        Self {
            status: Lock::new(SpeechModelStatus::Absent),
            seen: Lock::default(),
        }
    }
}
impl Models {
    fn record(&self, call: &str) {
        self.seen.lock().push(call.into());
    }
}
fn row(direction: SpeechDirection, done: bool) -> SpeechJob {
    SpeechJob {
        direction: Some(direction),
        engine: Some("fake".into()),
        phase: Some(if done {
            SpeechPhase::Done
        } else {
            SpeechPhase::Queued
        }),
        ..SpeechJob::new("job".into(), done)
    }
}
struct Updates(VecDeque<SpeechJob>);
impl Stream for Updates {
    type Item = SpeechJob;
    fn poll_next(mut self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Option<SpeechJob>> {
        Poll::Ready(self.0.pop_front())
    }
}
impl Inference for Models {
    fn speech_catalog(&self, _: SpeechDirection) -> ApiFuture<'_, SpeechCatalog> {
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
    fn speech_readiness(&self, model: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        Box::pin(async move {
            self.record(&format!("read:{:?}:{}", model.direction, model.engine));
            Ok(SpeechModelState::new(self.status.get()))
        })
    }
    fn prepare(&self, model: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        Box::pin(async move {
            self.record(&format!(
                "prepare:{:?}:{}",
                model.voice.as_deref(),
                model.license_accepted
            ));
            Ok(SpeechModelState {
                phase: Some("transfer".into()),
                progress: Some(0),
                ..SpeechModelState::new(SpeechModelStatus::Downloading)
            })
        })
    }
    fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, SpeechJob> {
        Box::pin(async move {
            self.record("submit");
            match work {
                SpeechBatch::Transcribe {
                    engine,
                    wav,
                    preserve_audio,
                    ..
                } => {
                    assert!(!preserve_audio);
                    assert_eq!(engine, "fake");
                    assert_eq!(wav.len(), 44);
                    Ok(row(SpeechDirection::Transcribe, false))
                }
                SpeechBatch::Synthesize(work) => {
                    assert!(work.text.encode_utf16().count() > 280);
                    Ok(row(SpeechDirection::Synthesize, false))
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
    fn speech_job(&self, id: String) -> ApiFuture<'_, Option<SpeechJob>> {
        Box::pin(async move {
            Ok(match id.as_str() {
                "speech-job" => Some(row(SpeechDirection::Synthesize, false)),
                "voice-job" => Some(row(SpeechDirection::Transcribe, false)),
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
                row(SpeechDirection::Transcribe, false),
                row(SpeechDirection::Transcribe, true),
                row(SpeechDirection::Transcribe, false),
            ])));
            Ok(stream)
        })
    }
    fn voices(&self, _: String) -> ApiFuture<'_, Vec<SpeechVoice>> {
        Box::pin(async { Ok(vec![SpeechVoice::new("pocket".into(), "Pocket".into())]) })
    }
    fn import_voice(&self, engine: String, clip: VoiceClip) -> ApiFuture<'_, SpeechVoice> {
        Box::pin(async move {
            assert_eq!(engine, "fake");
            assert_eq!(clip.name.as_deref(), Some("Example"));
            assert_eq!(clip.bytes, b"clip");
            Ok(SpeechVoice::new("pocket".into(), "Example".into()))
        })
    }
    fn update_voice(
        &self,
        _: String,
        id: String,
        changes: VoiceEdit,
    ) -> ApiFuture<'_, Option<SpeechVoice>> {
        Box::pin(async move {
            assert_eq!(json!(changes), json!({"name":"New","text":null}));
            Ok(Some(SpeechVoice::new(id, "New".into())))
        })
    }
    fn forget_voice(&self, _: String, id: String) -> ApiFuture<'_, bool> {
        Box::pin(async move { Ok(id == "pocket") })
    }
    fn load_decision(&self, model: String, accepted: bool) -> DecisionFuture<'_, ()> {
        assert_eq!(accepted, model != "d3-edge");
        self.record("load");
        Box::pin(async { Ok(()) })
    }
    fn decision_residency(&self, _: String, _: Precision) -> ApiFuture<'_, Residency> {
        Box::pin(async {
            Ok(Residency {
                installed: true,
                ..Default::default()
            })
        })
    }
    fn decide(&self, work: LocalDecision) -> DecisionFuture<'_, DecisionAnswer> {
        Box::pin(async move {
            assert_eq!(work.model_id, "d3-edge");
            assert_eq!(work.precision, Precision::Int8);

            if !work.input.images.is_empty() {
                assert_eq!(work.input.images, vec![b"\x89PNG\r\n\x1a\n".to_vec()]);
                return Err(DecisionRefusal::ProjectorNotInstalled);
            }
            let q = &work.input.questions[0];
            match q.id.as_str() {
                "routing" => {
                    assert_eq!(work.input.state, json!({"z":1,"a":[2,"é"]}));
                    assert_eq!(q.kind, QuestionKind::Choice);
                    assert_eq!(q.criteria, json!(["local", "delegate"]));
                }
                "completion" => {
                    assert_eq!(work.input.state, json!(["finished"]));
                    assert_eq!(q.kind, QuestionKind::Noul);
                    assert!(q.criteria.is_null());
                }
                "check" => assert_eq!(q.kind, QuestionKind::Score),
                other => panic!("unexpected question: {other}"),
            }
            if q.id != "check" {
                return Ok(work.answer(BTreeMap::new(), 0));
            }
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
                tts: Some("pokka-local"),
                detector: true,
                asr_providers: vec!["openai-codex/transcribe".into()],
                ..LiveReadiness::default()
            })
        })
    }
}

#[test]
fn installed_batch_uses_readiness_prepare_job_and_voice_ports() {
    let models = Arc::new(Models::default());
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
        models.seen.lock().as_slice(),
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
        let seen = models.seen.lock();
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
        refusal(&g, expect_audio, 425, "engine-not-ready")["speech_model"],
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
    models.status.set(SpeechModelStatus::Ready);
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
    assert_eq!(inline.headers.get(Header::ContentType), Some("audio/wav"));
    assert_eq!(inline.headers.get(Header::ContentLength), Some("8"));
    assert_eq!(inline.headers.get(Header::CacheControl), Some("no-store"));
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
            .lock()
            .iter()
            .any(|entry| entry == "forget:speech-job")
    );
    assert!(
        !models
            .seen
            .lock()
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
        response.headers.get(Header::ContentType),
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
    let imported = check(
        &g,
        request("POST", "/v1/speech/voices?name=Example").with_body(b"clip".to_vec()),
        201,
        "speech_voice",
    );
    assert_eq!(imported["engine"]["id"], "fake");
    for wrong in [
        json!({}),
        json!({"name":5}),
        json!({"name":"New","extra":1}),
        json!(["New"]),
    ] {
        refusal(
            &g,
            body(request("PATCH", "/v1/speech/voices/pocket"), &wrong),
            400,
            "invalid-request",
        );
    }
    check(
        &g,
        body(
            request("PATCH", "/v1/speech/voices/pocket"),
            &json!({"name":"New","text":null}),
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
    caps: Lock<Value>,
    claimed: AtomicBool,
    closed: AtomicBool,
}

fn voice_state() -> Value {
    json!({"voice_session_id":VID,"capture_generation":0,"output_epoch":0,
        "capture":"off","utterance":"idle","agent":"idle","output":"idle"})
}

impl VoiceMedia for Media {
    fn start(&self, req: LiveStart) -> ApiFuture<'_, VoiceLiveStart> {
        Box::pin(async move {
            assert_eq!(req.origin.as_deref(), Some("https://companion.example"));
            assert_eq!(req.session, SID);
            assert!(req.readiness.asr && req.readiness.tts.is_some());
            let caps = self.caps.lock();
            let LiveKind::Talk(talk) = req.kind else {
                panic!("not a talk");
            };
            let started = json!({"voice_session_id": VID, "client_id": talk.client_id,
                "media_path": scoped(&format!("voice/live/{VID}/media")), "ticket":"test-ticket",
                "state": voice_state(), "limits": caps["limits"], "capabilities": *caps});
            Ok(serde_json::from_value(started).unwrap())
        })
    }
    fn snapshot(
        &self,
        sid: String,
        vid: String,
    ) -> ApiFuture<'_, Option<vis_contract::voice::VoiceSnapshot>> {
        Box::pin(async move {
            Ok(
                (sid == SID && vid == VID && !self.closed.load(Ordering::SeqCst))
                    .then(|| json!({"state":voice_state(),"receipts":[]}))
                    .map(|snapshot| serde_json::from_value(snapshot).unwrap()),
            )
        })
    }
    fn close(&self, sid: String, vid: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            Ok(sid == SID && vid == VID && !self.closed.swap(true, Ordering::SeqCst))
        })
    }
    fn claim(&self, req: VoiceTicket) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            Ok(req.session == SID
                && req.voice == VID
                && req.origin.as_deref() == Some("https://companion.example")
                && req.ticket == "test-ticket"
                && !self.closed.load(Ordering::SeqCst)
                && !self.claimed.swap(true, Ordering::SeqCst))
        })
    }
}

#[test]
fn live_host_can_claim_a_scoped_ticket_before_bearer_auth() {
    let media = Arc::new(Media::default());
    let g = gateway(
        Services {
            inference: Some(Arc::new(Models::default())),
            voice_media: Some(media.clone()),
            store: Arc::new(StoredSession { archived: false }),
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
    *media.caps.lock() = caps;
    let start = ready(g.handle(auth(origin(body(
        request("POST", &scoped("voice/live")),
        &live_start(),
    )))));
    assert_eq!(start.headers.get(Header::CacheControl), Some("no-store"));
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
        response.headers.get(Header::WebSocketProtocol),
        Some("vis-voice.v1")
    );
    assert_eq!(response.headers.get(Header::CacheControl), Some("no-store"));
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

#[test]
fn load_accepts_only_catalog_models() {
    let models = Arc::new(Models::default());
    let g = gateway(
        Services {
            inference: Some(models.clone()),
            ..Default::default()
        },
        false,
    )
    .0;
    decision(
        &g,
        request("POST", "/v1/decisions/models/other/load"),
        404,
        "unknown-model",
    );
    check(
        &g,
        request("POST", "/v1/decisions/models/d3-edge/load"),
        200,
        "decision_model",
    );
    let liquid = || request("POST", "/v1/decisions/models/d1-3B/load");
    decision(
        &g,
        body(liquid(), &json!({"accept_license":"yes"})),
        400,
        "invalid-request",
    );
    check(
        &g,
        body(liquid(), &json!({"accept_license":true})),
        200,
        "decision_model",
    );
    assert_eq!(models.seen.lock().as_slice(), ["load", "load"]);
}

#[test]
fn decision_ports_keep_json_state_and_typed_local_refusals() {
    let models = Arc::new(Models::default());
    let g = gateway(
        Services {
            inference: Some(models.clone()),
            ..Default::default()
        },
        false,
    )
    .0;
    let decide = |b| body(request("POST", "/v1/systemone"), &b);
    let local = |state: &str| {
        decide(json!({"model":"d3-edge","state":state,
        "questions":{"check":{"type":"score","criteria":["off","on"], "instructions":"Judge the state"}}}))
    };
    let photo = json!({"model":"d3-edge", "state":null,"task":"intent","images":["data:image/png;base64,iVBORw0KGgo="]});
    assert_schema("gateway", "decision_request", &photo);
    let missing = decision(&g, decide(photo), 409, "model-not-installed");
    assert_eq!(missing["is_public"], true);
    assert!(missing["message"].as_str().unwrap().contains("--projector"));
    decision(&g, local("shutdown"), 503, "unavailable");
    let long = refusal(&g, local("too large"), 400, "input-too-long");
    assert_eq!(long["is_public"], true);
    assert_eq!(long["input_tokens"], 300);
    assert_eq!(long["max_input_tokens"], 256);
    let empty = check(
        &g,
        decide(json!({"model":"d3-edge","precision":"int8","state":"ready","questions":{}})),
        200,
        "decision_answer",
    );
    assert_eq!(empty["routing"]["precision"], "int8");
    assert_eq!(empty["model"], "d3-edge");

    assert_eq!(models.seen.lock().as_slice(), ["decision", "decision"]);
    for input in [
        json!({"state":{"z":1,"a":[2,"é"]},"task":"routing","criteria":["local","delegate"]}),
        json!({"state":["finished"],"task":"completion"}),
    ] {
        assert_schema("gateway", "decision_request", &input);
        check(&g, decide(input), 200, "decision_answer");
    }
}
