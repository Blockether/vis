use crate::{failure, nonce, speech::Worker};
use futures_util::stream;
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
    time::{SystemTime, UNIX_EPOCH},
};
use tokio::sync::broadcast;
use vis_gateway_core::{
    ApiError,
    ports::{Audio, JobUpdates, RemoteSpeech, SpeechBatch},
};

const MAX_JOBS: usize = 64;
const TTL_MS: u64 = 10 * 60 * 1000;

#[derive(Debug)]
struct Job {
    row: Value,
    audio: Option<Audio>,
    tx: broadcast::Sender<Value>,
}

#[derive(Debug, Default)]
pub(crate) struct Jobs(Mutex<HashMap<String, Job>>);

fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as u64
}

impl Jobs {
    /// Record a queued job for `work` and return its id and first row.
    fn admit(&self, work: &SpeechBatch) -> Result<(String, Value), ApiError> {
        let id = format!("vj_{}", nonce().map_err(|e| failure(e.to_string()))?);
        let (direction, engine, voice) = match &work {
            SpeechBatch::Transcribe { engine, .. } => ("transcribe", engine, None),
            SpeechBatch::Synthesize(work) => ("synthesize", &work.engine, work.voice.as_ref()),
        };
        let at = now();
        let mut row = json!({"id":id, "direction":direction, "engine":engine, "phase":"queued", "progress":0,
            "is_done":false, "created_at":at, "updated_at":at});
        if let Some(voice) = voice {
            row["voice"] = json!(voice);
        }
        {
            let mut jobs = self.0.lock().expect("speech job lock");
            jobs.retain(|_, job| {
                job.row["is_done"] != true
                    || at.saturating_sub(job.row["updated_at"].as_u64().unwrap_or(at)) < TTL_MS
            });
            while jobs.len() >= MAX_JOBS {
                let Some(oldest) = jobs
                    .iter()
                    .filter(|(_, job)| job.row["is_done"] == true)
                    .min_by_key(|(_, job)| job.row["updated_at"].as_u64())
                    .map(|(id, _)| id.clone())
                else {
                    return Err(failure("There are too many active speech jobs"));
                };
                jobs.remove(&oldest);
            }
            jobs.insert(
                id.clone(),
                Job {
                    row: row.clone(),
                    audio: None,
                    tx: broadcast::channel(32).0,
                },
            );
        }
        Ok((id, row))
    }

    pub(crate) fn submit(
        self: &Arc<Self>,
        worker: Arc<Worker>,
        work: SpeechBatch,
    ) -> Result<Value, ApiError> {
        let (id, row) = self.admit(&work)?;
        let jobs = self.clone();
        tokio::task::spawn_blocking(move || {
            jobs.advance(&id, "preparing", 0, None, None);
            let result = match work {
                SpeechBatch::Transcribe {
                    wav,
                    engine,
                    preserve_audio,
                } => {
                    jobs.advance(&id, "transcribing", 0, None, None);
                    worker
                        .transcribe(&engine, &wav, preserve_audio, |progress| {
                            if progress < 100 {
                                jobs.advance(&id, "transcribing", progress, None, None);
                            }
                        })
                        .map(|row| (row, None))
                }
                SpeechBatch::Synthesize(request) => {
                    jobs.advance(&id, "synthesizing", 0, None, None);
                    worker.synthesize(&request, |progress| {
                        jobs.advance(&id, "synthesizing", progress, None, None);
                    }).map(|(rate, audio)| (json!({"audio":{
                        "media_type":"audio/wav", "bytes":audio.bytes.len(), "sample_rate":rate
                    }}), Some(audio)))
                }
            };
            match result {
                Ok((row, audio)) => jobs.advance(&id, "done", 100, Some(row), audio),
                Err(error) => jobs.advance(&id, "failed", 0, Some(json!({"error":error})), None),
            }
        });
        Ok(row)
    }

    /// Run `work` on a provider engine. The provider reports no progress.
    pub(crate) fn submit_remote(
        self: &Arc<Self>,
        remote: std::rc::Rc<dyn RemoteSpeech>,
        work: SpeechBatch,
    ) -> Result<Value, ApiError> {
        let (id, row) = self.admit(&work)?;
        let jobs = self.clone();
        tokio::task::spawn_local(async move {
            let result = match work {
                SpeechBatch::Transcribe { engine, wav, .. } => {
                    jobs.advance(&id, "transcribing", 0, None, None);
                    remote
                        .transcribe(engine, wav, None)
                        .await
                        .map(|text| (json!({"text": text, "segments": []}), None))
                }
                SpeechBatch::Synthesize(request) => {
                    jobs.advance(&id, "synthesizing", 0, None, None);
                    remote.synthesize(request).await.map(|audio| {
                        let row = json!({"audio": {"media_type": audio.media_type.clone()
                            .unwrap_or_else(|| "audio/wav".into()), "bytes": audio.bytes.len()}});
                        (row, Some(audio))
                    })
                }
            };
            match result {
                Ok((row, audio)) => jobs.advance(&id, "done", 100, Some(row), audio),
                Err(error) => {
                    let error = error.envelope()["error"]["message"].clone();
                    jobs.advance(&id, "failed", 0, Some(json!({"error": error})), None)
                }
            }
        });
        Ok(row)
    }

    fn advance(
        &self,
        id: &str,
        phase: &str,
        progress: u32,
        extra: Option<Value>,
        audio: Option<Audio>,
    ) {
        let mut jobs = self.0.lock().expect("speech job lock");
        let Some(job) = jobs.get_mut(id) else {
            return;
        };
        let row = &mut job.row;
        let progress = if phase == "failed" {
            row["progress"].as_u64().unwrap_or(0) as u32
        } else {
            progress
        };
        row["phase"] = json!(phase);
        row["progress"] = json!(progress);
        row["is_done"] = json!(matches!(phase, "done" | "failed"));
        row["updated_at"] = json!(now());
        if let Some(Value::Object(fields)) = extra {
            row.as_object_mut().expect("job row").extend(fields);
        }
        if let Some(audio) = audio {
            job.audio = Some(audio);
        }
        let _ = job.tx.send(row.clone());
    }

    pub(crate) fn row(&self, id: &str) -> Option<Value> {
        self.0
            .lock()
            .expect("speech job lock")
            .get(id)
            .map(|job| job.row.clone())
    }

    pub(crate) fn audio(&self, id: &str) -> Option<Audio> {
        self.0
            .lock()
            .expect("speech job lock")
            .get(id)
            .and_then(|job| job.audio.clone())
    }

    pub(crate) fn forget(&self, id: &str) {
        self.0.lock().expect("speech job lock").remove(id);
    }

    pub(crate) fn updates(&self, id: &str) -> JobUpdates {
        let state = self
            .0
            .lock()
            .expect("speech job lock")
            .get(id)
            .map(|job| (Some(job.row.clone()), job.tx.subscribe()));
        Box::pin(stream::unfold(state, |state| async move {
            let (snapshot, mut updates) = state?;
            let row = if let Some(row) = snapshot {
                row
            } else {
                loop {
                    match updates.recv().await {
                        Ok(row) => break row,
                        Err(broadcast::error::RecvError::Lagged(_)) => {}
                        Err(broadcast::error::RecvError::Closed) => return None,
                    }
                }
            };
            let next = (row["is_done"] != true).then_some((None, updates));
            Some((row, next))
        }))
    }
}
