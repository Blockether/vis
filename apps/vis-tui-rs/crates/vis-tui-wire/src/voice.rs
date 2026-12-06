//! HTTP model and job routes. Voice jobs have their own stream, not session replay.

use crate::{
    Client, Error,
    client::{COLD_WAIT, READ_WAIT, encoded},
};
use eventsource_stream::Eventsource;
use futures::StreamExt;
use reqwest::{Method, RequestBuilder, Response, StatusCode};
use serde_json::{Value, json};
use std::{path::Path, time::Duration};
use tokio::{fs::File, io::AsyncWriteExt, time::sleep};
use tokio_util::io::ReaderStream;

const MODEL_POLL: Duration = Duration::from_millis(400);
const SPEECH_WAIT: Duration = Duration::from_secs(600);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum VoiceDirection {
    Transcribe,
    Synthesize,
}

impl VoiceDirection {
    fn route(self) -> &'static str {
        match self {
            Self::Transcribe => "voice",
            Self::Synthesize => "speech",
        }
    }

    fn session_path(self, sid: &str) -> String {
        format!("/v1/sessions/{}/{}", encoded(sid), self.route())
    }

    fn job_path(self, sid: &str, id: &str) -> String {
        format!("{}/jobs/{}", self.session_path(sid), encoded(id))
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct VoiceOptions<'a> {
    pub engine: Option<&'a str>,
    pub voice_id: Option<&'a str>,
    pub is_license_accepted: Option<bool>,
}

impl VoiceOptions<'_> {
    fn query(self, mut builder: RequestBuilder, model: bool) -> RequestBuilder {
        if let Some(engine) = self.engine {
            builder = builder.query(&[("engine", engine)]);
        }
        if model && let Some(id) = self.voice_id {
            builder = builder.query(&[("voice_id", id)]);
        }
        builder
    }
}

impl Client {
    /// Prepare a gateway-owned voice engine and report the model states until ready.
    pub async fn prepare_voice_model(
        &self,
        direction: VoiceDirection,
        options: VoiceOptions<'_>,
        mut progress: impl FnMut(&Value),
    ) -> Result<Value, Error> {
        let path = format!("/v1/{}/model", direction.route());
        let mut method = Method::POST;
        loop {
            let mut request = options.query(self.request(method.clone(), &path), true);
            if direction == VoiceDirection::Synthesize
                && method == Method::POST
                && let Some(accepted) = options.is_license_accepted
            {
                request = request.query(&[("is_license_accepted", accepted)]);
            }
            let model: Value = self.json(request, COLD_WAIT).await?;
            progress(&model);
            match model["status"].as_str() {
                Some("ready") => return Ok(model),
                Some("failed") => {
                    return Err(gateway_error(&model, "speech model preparation failed"));
                }
                Some("loading") | Some("missing") | Some("preparing") => {}
                // The gateway can add more intermediate states; reject malformed replies only.
                Some(_) => {}
                None => return Err(Error::Decode),
            }
            sleep(MODEL_POLL).await;
            method = Method::GET;
        }
    }

    async fn await_voice_job(
        &self,
        path: &str,
        progress: &mut impl FnMut(&Value),
    ) -> Result<Value, Error> {
        let response = self
            .send(
                self.request(Method::GET, &format!("{path}/events"))
                    .header("Accept", "text/event-stream")
                    .timeout(SPEECH_WAIT),
            )
            .await?;
        let mut events = response.bytes_stream().eventsource();
        while let Some(event) = events.next().await {
            let event = event.map_err(|_| Error::Http("invalid speech job stream".into()))?;
            let mut job: Value = serde_json::from_str(&event.data).map_err(|_| Error::Decode)?;
            if job["is_elided"].as_bool() == Some(true) {
                job = self
                    .json(self.request(Method::GET, path), READ_WAIT)
                    .await?;
            }
            progress(&job);
            if job["is_done"].as_bool() == Some(true) {
                return if let Some(error) = job["error"].as_str() {
                    Err(Error::Http(error.to_owned()))
                } else {
                    Ok(job)
                };
            }
        }
        Err(Error::Http(
            "speech job stream closed before completion".into(),
        ))
    }

    async fn forget_voice_job(&self, path: &str) {
        // Cleanup must not hide a successful result or the original job error.
        let _ = self
            .send(self.request(Method::DELETE, path).timeout(READ_WAIT))
            .await;
    }

    /// Stream a WAV file to the gateway and return the final transcript.
    pub async fn transcribe_audio(
        &self,
        sid: &str,
        file: &Path,
        options: VoiceOptions<'_>,
        mut progress: impl FnMut(&Value),
    ) -> Result<String, Error> {
        let direction = VoiceDirection::Transcribe;
        self.prepare_voice_model(direction, options, &mut progress)
            .await?;
        let file = File::open(file).await.map_err(local_error)?;
        let len = file.metadata().await.map_err(local_error)?.len();
        let request = options
            .query(
                self.request(Method::POST, &direction.session_path(sid)),
                false,
            )
            .header("Content-Type", "audio/wav")
            .header("Content-Length", len)
            .body(reqwest::Body::wrap_stream(ReaderStream::new(file)));
        let job: Value = self.json(request, COLD_WAIT).await?;
        let path = direction.job_path(sid, job_id(&job)?);
        let result = self.await_voice_job(&path, &mut progress).await;
        self.forget_voice_job(&path).await;
        Ok(result?["text"].as_str().unwrap_or_default().into())
    }

    /// Stream synthesized audio into a file owned by the caller.
    pub async fn synthesize_speech(
        &self,
        sid: &str,
        text: &str,
        file: &Path,
        options: VoiceOptions<'_>,
        mut progress: impl FnMut(&Value),
    ) -> Result<(), Error> {
        let direction = VoiceDirection::Synthesize;
        self.prepare_voice_model(direction, options, &mut progress)
            .await?;
        let mut body = json!({"text": text});
        if let Some(voice) = options.voice_id {
            body["voice"] = json!(voice);
        }
        let request = options
            .query(
                self.request(Method::POST, &direction.session_path(sid)),
                false,
            )
            .json(&body)
            .timeout(SPEECH_WAIT);
        let response = self.send(request).await?;
        match response.status() {
            StatusCode::OK => self.write_audio(response, file, None).await,
            StatusCode::ACCEPTED => {
                let job: Value = response.json().await.map_err(|e| self.transport(e))?;
                let path = direction.job_path(sid, job_id(&job)?);
                let result = async {
                    self.await_voice_job(&path, &mut progress).await?;
                    self.read_voice_file(&format!("{path}/audio"), file, None)
                        .await
                }
                .await;
                self.forget_voice_job(&path).await;
                result
            }
            status => Err(Error::Http(format!("gateway HTTP {}", status.as_u16()))),
        }
    }

    /// Download bytes for a persisted recording. Stop if the cache cannot hold them.
    pub async fn fetch_turn_recording(
        &self,
        sid: &str,
        turn: &str,
        attachment: &str,
        file: &Path,
        limit: u64,
    ) -> Result<(), Error> {
        let path = format!(
            "/v1/sessions/{}/turns/{}/attachments/{}",
            encoded(sid),
            encoded(turn),
            encoded(attachment)
        );
        self.read_voice_file(&path, file, Some(limit)).await
    }

    /// Download a produced recording without storing its body in memory.
    pub async fn fetch_iteration_recording(
        &self,
        sid: &str,
        iteration: &str,
        index: u64,
        file: &Path,
    ) -> Result<(), Error> {
        let path = format!(
            "/v1/sessions/{}/iterations/{}/attachments/{index}",
            encoded(sid),
            encoded(iteration)
        );
        self.read_voice_file(&path, file, None).await
    }

    async fn read_voice_file(
        &self,
        path: &str,
        file: &Path,
        limit: Option<u64>,
    ) -> Result<(), Error> {
        let response = self
            .send(self.request(Method::GET, path).timeout(COLD_WAIT))
            .await?;
        if response.status() != StatusCode::OK {
            return Err(Error::Http(
                "The gateway has no bytes for this recording".into(),
            ));
        }
        self.write_audio(response, file, limit).await
    }

    async fn write_audio(
        &self,
        mut response: Response,
        file: &Path,
        limit: Option<u64>,
    ) -> Result<(), Error> {
        let too_large = || Error::Http("The recording exceeds the attachment cache limit".into());
        if let Some((limit, len)) = limit.zip(response.content_length())
            && len > limit
        {
            return Err(too_large());
        }
        let mut out = File::create(file).await.map_err(local_error)?;
        let mut size = 0u64;
        while let Some(bytes) = response.chunk().await.map_err(|e| self.transport(e))? {
            size = size.saturating_add(bytes.len() as u64);
            if limit.is_some_and(|max| size > max) {
                return Err(too_large());
            }
            out.write_all(&bytes).await.map_err(local_error)?;
        }
        out.flush().await.map_err(local_error)
    }
}

fn job_id(value: &Value) -> Result<&str, Error> {
    value["id"]
        .as_str()
        .filter(|id| !id.is_empty())
        .ok_or(Error::Decode)
}

fn gateway_error(value: &Value, fallback: &str) -> Error {
    let error = value["error"].as_str().unwrap_or(fallback);
    let action = value["remediation"].as_str().filter(|s| !error.contains(s));
    Error::Http(action.map_or_else(|| error.into(), |s| format!("{error} {s}")))
}

fn local_error(error: std::io::Error) -> Error {
    Error::Http(format!("Cannot read or write audio: {error}"))
}
