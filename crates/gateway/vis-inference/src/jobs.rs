use crate::{AsrResult, failure, nonce, speech::Worker};
use futures_util::stream;
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock},
    time::{SystemTime, UNIX_EPOCH},
};
use tokio::sync::broadcast;
use vis_gateway_core::{
    ApiError,
    ports::{Audio, JobUpdates, RemoteSpeech, SpeechBatch},
};

const MAX_JOBS: usize = 64;
const TTL_MS: u64 = 10 * 60 * 1000;
/// Dev builds keep this many transcription jobs; previews make many per dictation.
const KEEP_RECORDED: usize = 300;

#[derive(Debug)]
struct Job {
    row: Value,
    audio: Option<Audio>,
    tx: broadcast::Sender<Value>,
    /// Dev builds: the directory that keeps this transcription's audio and result.
    record: Option<PathBuf>,
}

/// Jobs, and in dev builds the directory that keeps each transcription.
#[derive(Debug, Default)]
pub(crate) struct Jobs(Mutex<HashMap<String, Job>>, OnceLock<PathBuf>);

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
        let record = match work {
            SpeechBatch::Transcribe { wav, .. } => self.record(&id, at, wav),
            SpeechBatch::Synthesize(_) => None,
        };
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
                    record,
                },
            );
        }
        Ok((id, row))
    }

    /// Dev builds keep every transcription in `dir`: `<created_at>-<job>/input.wav` and
    /// `result.json`. Only the newest `KEEP_RECORDED` jobs stay.
    pub(crate) fn record_to(&self, dir: PathBuf) {
        let _ = self.1.set(dir);
    }

    /// Keep the audio of a new transcription. Recording is best effort.
    fn record(&self, id: &str, at: u64, wav: &[u8]) -> Option<PathBuf> {
        let root = self.1.get()?;
        prune(root, KEEP_RECORDED.saturating_sub(1));
        let dir = root.join(format!("{at}-{id}"));
        fs::create_dir_all(&dir).ok()?;
        fs::write(dir.join("input.wav"), wav).ok()?;
        Some(dir)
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
            let result = jobs.run_local(&id, &worker, work);
            jobs.finish(&id, result.map_err(|error| json!(error)));
        });
        Ok(row)
    }

    fn run_local(
        &self,
        id: &str,
        worker: &Worker,
        work: SpeechBatch,
    ) -> Result<(Value, Option<Audio>), String> {
        match work {
            SpeechBatch::Transcribe {
                wav,
                engine,
                preserve_audio,
                session,
            } => {
                self.advance(id, "transcribing", 0, None, None);
                worker
                    .transcribe(
                        &engine,
                        &wav,
                        preserve_audio,
                        session.as_ref(),
                        |progress| {
                            if progress < 100 {
                                self.advance(id, "transcribing", progress, None, None);
                            }
                        },
                    )
                    .map(|result| (result.into_gateway(), None))
            }
            SpeechBatch::Synthesize(request) => {
                self.advance(id, "synthesizing", 0, None, None);
                worker
                    .synthesize(&request, |progress| {
                        self.advance(id, "synthesizing", progress, None, None);
                    })
                    .map(|(rate, audio)| {
                        (
                            json!({"audio":{
                        "media_type":"audio/wav", "bytes":audio.bytes.len(), "sample_rate":rate
                    }}),
                            Some(audio),
                        )
                    })
            }
        }
    }

    fn finish(&self, id: &str, result: Result<(Value, Option<Audio>), Value>) {
        match result {
            Ok((row, audio)) => self.advance(id, "done", 100, Some(row), audio),
            Err(error) => self.advance(id, "failed", 0, Some(json!({"error": error})), None),
        }
    }

    /// Run `work` on a provider engine. The provider reports no progress. When
    /// it fails and a local engine is installed, the local engine does the work;
    /// the row then names that engine and the provider error under `fallback`.
    pub(crate) fn submit_remote(
        self: &Arc<Self>,
        remote: std::rc::Rc<dyn RemoteSpeech>,
        worker: Arc<Worker>,
        work: SpeechBatch,
    ) -> Result<Value, ApiError> {
        let (id, row) = self.admit(&work)?;
        let jobs = self.clone();
        tokio::task::spawn_local(async move {
            let result = match work.clone() {
                SpeechBatch::Transcribe { engine, wav, .. } => {
                    jobs.advance(&id, "transcribing", 0, None, None);
                    remote
                        .transcribe(engine, wav, None)
                        .await
                        .map(|text| (AsrResult::text_only(text).into_gateway(), None))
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
            let error = match result {
                Ok(done) => return jobs.finish(&id, Ok(done)),
                Err(error) => error.envelope()["error"]["message"].clone(),
            };
            let Some(local) = local_fallback(&worker, work) else {
                return jobs.finish(&id, Err(error));
            };
            let engine = match &local {
                SpeechBatch::Transcribe { engine, .. } => engine.clone(),
                SpeechBatch::Synthesize(request) => request.engine.clone(),
            };
            let run = jobs.clone();
            let task_id = id.clone();
            let result =
                tokio::task::spawn_blocking(move || run.run_local(&task_id, &worker, local))
                    .await
                    .unwrap_or_else(|_| Err("The local speech engine failed".into()));
            let result = result
                .map(|(mut row, audio)| {
                    row["fallback"] = json!({"engine": engine, "error": error});
                    (row, audio)
                })
                .map_err(|local| {
                    json!(format!(
                        "{}; local {engine}: {local}",
                        error.as_str().unwrap_or("The provider failed")
                    ))
                });
            jobs.finish(&id, result);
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
        if row["is_done"] == true
            && let Some(dir) = &job.record
            && let Ok(text) = serde_json::to_vec_pretty(row)
        {
            fs::write(dir.join("result.json"), text).ok();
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

/// Keeps the newest `keep` job directories under `root`. Names start with the creation time.
fn prune(root: &Path, keep: usize) {
    let mut dirs: Vec<PathBuf> = fs::read_dir(root)
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| path.is_dir())
        .collect();
    dirs.sort();
    let excess = dirs.len().saturating_sub(keep);
    for dir in dirs.into_iter().take(excess) {
        fs::remove_dir_all(dir).ok();
    }
}

/// The same work on an installed local engine, or `None` when none is installed.
pub(crate) fn local_fallback(worker: &Worker, work: SpeechBatch) -> Option<SpeechBatch> {
    let ready = worker.live_readiness();
    match work {
        SpeechBatch::Transcribe {
            wav,
            preserve_audio,
            session,
            ..
        } => ready.asr.then(|| SpeechBatch::Transcribe {
            engine: crate::asr::ENGINE.into(),
            wav,
            preserve_audio,
            session,
        }),
        SpeechBatch::Synthesize(request) => ready.tts.map(|engine| {
            SpeechBatch::Synthesize(vis_gateway_core::ports::SpeechWork {
                engine: engine.into(),
                voice: None,
                ..request
            })
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn transcribe(wav: &[u8]) -> SpeechBatch {
        SpeechBatch::Transcribe {
            engine: "local".into(),
            wav: wav.to_vec(),
            preserve_audio: true,
            session: None,
        }
    }

    #[test]
    fn dev_builds_keep_each_transcription_and_its_result() {
        let root = std::env::temp_dir().join(format!("vis-dictation-debug-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        let jobs = Jobs::default();
        jobs.record_to(root.clone());
        let (id, _) = jobs.admit(&transcribe(b"RIFF-audio")).expect("admit");
        jobs.finish(&id, Ok((json!({"text": "the last words"}), None)));
        let dirs: Vec<_> = fs::read_dir(&root)
            .expect("record root")
            .flatten()
            .collect();
        assert_eq!(dirs.len(), 1);
        let dir = dirs[0].path();
        assert_eq!(
            fs::read(dir.join("input.wav")).expect("audio"),
            b"RIFF-audio"
        );
        let result: Value =
            serde_json::from_slice(&fs::read(dir.join("result.json")).expect("result"))
                .expect("json");
        assert_eq!(result["text"], "the last words");
        assert_eq!(result["phase"], "done");
        fs::remove_dir_all(&root).ok();
    }

    #[test]
    fn only_the_newest_transcriptions_stay() {
        let root = std::env::temp_dir().join(format!("vis-dictation-prune-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        for at in ["100-a", "200-b", "300-c"] {
            fs::create_dir_all(root.join(at)).expect("dir");
        }
        prune(&root, 2);
        let mut kept: Vec<_> = fs::read_dir(&root)
            .expect("root")
            .flatten()
            .map(|e| e.file_name().into_string().expect("name"))
            .collect();
        kept.sort();
        assert_eq!(kept, ["200-b", "300-c"]);
        fs::remove_dir_all(&root).ok();
    }

    #[test]
    fn release_builds_record_nothing() {
        let jobs = Jobs::default();
        let (id, _) = jobs.admit(&transcribe(b"RIFF")).expect("admit");
        assert!(jobs.0.lock().expect("lock")[&id].record.is_none());
    }
}
