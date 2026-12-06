use super::recordings::{RecordingCache, persisted_recordings, produced_recording};
use serde_json::{Value, json};
use std::{path::PathBuf, thread, time::Duration};
use tiny_http::{Header, Method, Response, Server};
use vis_tui_wire::{
    Client, Target, VoiceOptions,
    model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL},
};

const GATEWAY: &str = include_str!(
    "../../../../../../packages/vis-contract/resources/vis-contract/fixtures/gateway-answers.json"
);
const WAV: &[u8] = b"RIFF....WAVEfmt ";

struct Step {
    method: Method,
    path: &'static str,
    request: Option<(&'static str, Vec<u8>)>,
    response: Vec<u8>,
    status: u16,
    content_type: &'static str,
}

impl Step {
    fn json(method: Method, path: &'static str, body: Value) -> Self {
        Self {
            method,
            path,
            request: None,
            response: serde_json::to_vec(&body).unwrap(),
            status: 200,
            content_type: "application/json",
        }
    }

    fn sse(path: &'static str, response: &str) -> Self {
        Self {
            method: Method::Get,
            path,
            request: None,
            response: response.as_bytes().into(),
            status: 200,
            content_type: "text/event-stream",
        }
    }

    fn bytes(method: Method, path: &'static str, data: &[u8]) -> Self {
        Self {
            method,
            path,
            request: None,
            response: data.into(),
            status: 200,
            content_type: "audio/wav",
        }
    }
}

fn serve(steps: Vec<Step>) -> (Target, thread::JoinHandle<()>) {
    let server = Server::http("127.0.0.1:0").unwrap();
    let address = server.server_addr().to_string();
    let target = Target::resolve(Some(&address), Some("test-value"), None, PathBuf::new()).unwrap();
    let fixture = serde_json::from_str::<Value>(GATEWAY).unwrap();
    let lease = fixture["answers"]["POST /v1/clients"].clone();
    let id = lease["client_id"].as_str().unwrap().to_owned();
    let protocol = json!({"protocol":PROTOCOL, "min_client":MIN_CLIENT_PROTOCOL, "min_gateway":MIN_GATEWAY_PROTOCOL, "version":null, "build":null});
    let start = [
        Step::json(
            Method::Get,
            "/healthz",
            json!({"status":"ok", "id":"test", "protocol":protocol}),
        ),
        Step::json(Method::Post, "/v1/clients", lease),
    ];
    let task = thread::spawn(move || {
        for (index, step) in start.into_iter().chain(steps).enumerate() {
            let mut request = server
                .recv_timeout(Duration::from_secs(8))
                .expect("HTTP request")
                .expect("no request before timeout");
            assert_eq!(request.method(), &step.method);
            assert_eq!(request.url(), step.path);
            let header = |name| {
                request
                    .headers()
                    .iter()
                    .find(|h| h.field.equiv(name))
                    .map(|h| h.value.as_str())
            };
            assert_eq!(header("Authorization"), Some("Bearer test-value"));
            if index >= 2 {
                assert_eq!(header("X-Vis-Client-Id"), Some(id.as_str()));
            }
            if let Some((content_type, body)) = step.request {
                assert_eq!(header("Content-Type"), Some(content_type));
                let mut actual = Vec::new();
                request.as_reader().read_to_end(&mut actual).unwrap();
                assert_eq!(actual, body);
            }
            request
                .respond(
                    Response::from_data(step.response)
                        .with_status_code(step.status)
                        .with_header(
                            Header::from_bytes("Content-Type", step.content_type).unwrap(),
                        ),
                )
                .unwrap();
        }
    });
    (target, task)
}

fn model(method: Method, path: &'static str, status: &str) -> Step {
    Step::json(
        method,
        path,
        json!({"engine":"test", "status":status, "phase":"preparing", "progress":40}),
    )
}

#[tokio::test]
async fn asr_streams_a_wave_upload_reads_an_elided_job_and_forgets_it() {
    let mut upload = Step::json(
        Method::Post,
        "/v1/sessions/one%2Ftwo/voice?engine=e%26x",
        json!({"id":"a b", "is_done":false}),
    );
    upload.request = Some(("audio/wav", WAV.into()));
    upload.status = 202;
    let path = "/v1/sessions/one%2Ftwo/voice/jobs/a%20b";
    let (target, server) = serve(vec![
        model(Method::Post, "/v1/voice/model?engine=e%26x", "loading"),
        model(Method::Get, "/v1/voice/model?engine=e%26x", "ready"),
        upload,
        Step::sse(
            "/v1/sessions/one%2Ftwo/voice/jobs/a%20b/events",
            r#"event: voice.job
data: {"id":"a b","is_done":false,"phase":"transcribing","progress":70}

event: voice.job
data: {"is_elided":true}

"#,
        ),
        Step::json(
            Method::Get,
            path,
            json!({"id":"a b", "is_done":true, "phase":"done", "text":"gateway transcript"}),
        ),
        Step::json(Method::Delete, path, json!({"forgotten":true})),
    ]);
    let client = Client::connect(target, "dev").await.unwrap();
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("recording.wav");
    std::fs::write(&file, WAV).unwrap();
    let mut observed = Vec::new();
    let options = VoiceOptions {
        engine: Some("e&x"),
        ..VoiceOptions::default()
    };
    let transcript = client
        .transcribe_audio("one/two", &file, options, |progress| {
            observed.push(progress["phase"].clone())
        })
        .await
        .unwrap();
    assert_eq!(transcript, "gateway transcript");
    assert_eq!(observed, ["preparing", "preparing", "transcribing", "done"]);
    server.join().unwrap();
}

#[tokio::test]
async fn synthesis_downloads_job_audio_and_accepts_immediate_audio() {
    let speech_model = "/v1/speech/model?engine=test&voice_id=voice&is_license_accepted=true";
    let speech = "/v1/sessions/speech-test/speech?engine=test";
    let request = Some((
        "application/json",
        br#"{"text":"hi","voice":"voice"}"#.to_vec(),
    ));
    let mut job = Step::json(Method::Post, speech, json!({"id":"j1", "is_done":false}));
    job.status = 202;
    job.request.clone_from(&request);
    let mut immediate = Step::bytes(Method::Post, speech, WAV);
    immediate.request = request;
    let (target, server) = serve(vec![
        model(Method::Post, speech_model, "ready"),
        job,
        Step::sse(
            "/v1/sessions/speech-test/speech/jobs/j1/events",
            r#"event: speech.job
data: {"id":"j1","is_done":true}

"#,
        ),
        Step::bytes(
            Method::Get,
            "/v1/sessions/speech-test/speech/jobs/j1/audio",
            WAV,
        ),
        Step::json(
            Method::Delete,
            "/v1/sessions/speech-test/speech/jobs/j1",
            json!({"forgotten":true}),
        ),
        model(Method::Post, speech_model, "ready"),
        immediate,
    ]);
    let client = Client::connect(target, "dev").await.unwrap();
    let dir = tempfile::tempdir().unwrap();
    let options = VoiceOptions {
        engine: Some("test"),
        voice_id: Some("voice"),
        is_license_accepted: Some(true),
    };
    for id in 0..2 {
        let file = dir.path().join(format!("sound-{id}.wav"));
        client
            .synthesize_speech("speech-test", "hi", &file, options, |_| {})
            .await
            .unwrap();
        assert_eq!(std::fs::read(file).unwrap(), WAV);
    }
    server.join().unwrap();
}

#[tokio::test]
async fn a_failed_job_with_no_audio_still_gets_deleted() {
    let (target, server) = serve(vec![
        model(Method::Post, "/v1/speech/model", "ready"),
        Step {
            status: 202,
            ..Step::json(
                Method::Post,
                "/v1/sessions/sid/speech",
                json!({"id":"j1", "is_done":false}),
            )
        },
        Step::sse(
            "/v1/sessions/sid/speech/jobs/j1/events",
            r#"data: {"id":"j1","is_done":true,"error":"gateway unavailable"}

"#,
        ),
        Step::json(
            Method::Delete,
            "/v1/sessions/sid/speech/jobs/j1",
            json!({"forgotten":true}),
        ),
    ]);
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("sound.wav");
    let client = Client::connect(target, "dev").await.unwrap();
    let error = client
        .synthesize_speech("sid", "hello", &file, VoiceOptions::default(), |_| {})
        .await
        .unwrap_err();
    assert_eq!(error.to_string(), "gateway unavailable");
    assert!(!file.exists());
    server.join().unwrap();
}

#[tokio::test]
async fn recordings_fetch_lazily_cache_and_refetch_evicted_files() {
    let url = "/v1/sessions/sid/turns/t1/attachments/att-1";
    let (target, server) = serve(vec![
        Step::bytes(Method::Get, url, WAV),
        Step::bytes(Method::Get, url, WAV),
        Step::bytes(
            Method::Get,
            "/v1/sessions/sid/iterations/it-1/attachments/1",
            WAV,
        ),
    ]);
    let client = Client::connect(target, "dev").await.unwrap();
    let dir = tempfile::tempdir().unwrap();
    let cache = RecordingCache::new(dir.path().into());
    let attachment = json!({"id":"att-1", "size":WAV.len(), "source":"user", "media_type":"audio/mp4", "filename":"memo.m4a"});
    let mut entries = persisted_recordings(Some("t1"), std::slice::from_ref(&attachment), &cache);
    assert!(entries[0].path.is_none());
    let file = cache.load(&client, "sid", &entries[0]).await.unwrap();
    assert_eq!(std::fs::read(file.path()).unwrap(), WAV);
    assert_eq!(
        cache
            .load(&client, "sid", &entries[0])
            .await
            .unwrap()
            .path(),
        file.path()
    );
    entries = persisted_recordings(Some("t1"), &[attachment], &cache);
    let path = entries[0].path.as_ref().unwrap();
    assert_eq!(path, file.path());
    std::fs::remove_file(path).unwrap();
    assert_eq!(
        std::fs::read(
            cache
                .load(&client, "sid", &entries[0])
                .await
                .unwrap()
                .path()
        )
        .unwrap(),
        WAV
    );
    let produced = produced_recording(
        Some("it-1"),
        &json!({"index":1, "media_type":"audio/mpeg", "filename":"answer.mp3"}),
    )
    .unwrap();
    let file = cache.load(&client, "sid", &produced).await.unwrap();
    assert_eq!(std::fs::read(file.path()).unwrap(), WAV);
    let path = file.path().to_path_buf();
    drop(file);
    assert!(!path.exists());
    server.join().unwrap();
}
