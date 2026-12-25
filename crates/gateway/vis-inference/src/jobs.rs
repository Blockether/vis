use crate::{
    AsrResult, failure, lock, nonce,
    speech::{Transcribed, Worker},
};
use futures_util::stream;
use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock},
    time::{SystemTime, UNIX_EPOCH},
};
use tokio::sync::broadcast;
use vis_contract::voice::{JobAudio, JobFallback, SpeechDirection, SpeechJob, SpeechPhase};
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
    row: SpeechJob,
    audio: Option<Audio>,
    tx: broadcast::Sender<SpeechJob>,
    /// Dev builds: the directory that keeps this transcription's audio and result.
    record: Option<PathBuf>,
}

/// What a finished job made.
enum Product {
    Words(Transcribed),
    Sound {
        audio: Audio,
        sample_rate: Option<u32>,
    },
}

/// Jobs, and in dev builds the directory that keeps each transcription.
#[derive(Debug, Default)]
pub(crate) struct Jobs(Mutex<HashMap<String, Job>>, OnceLock<PathBuf>);

fn now() -> u64 {
    let since = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default();
    u64::try_from(since.as_millis()).unwrap_or(u64::MAX)
}

impl Jobs {
    /// Record a queued job for `work` and return its id and first row.
    fn admit(&self, work: &SpeechBatch) -> Result<(String, SpeechJob), ApiError> {
        let id = format!("vj_{}", nonce().map_err(|e| failure(e.to_string()))?);
        let (direction, engine, voice) = match &work {
            SpeechBatch::Transcribe { engine, .. } => (SpeechDirection::Transcribe, engine, None),
            SpeechBatch::Synthesize(work) => (
                SpeechDirection::Synthesize,
                &work.engine,
                work.voice.clone(),
            ),
        };
        let at = now();
        let record = match work {
            SpeechBatch::Transcribe { wav, .. } => self.record(&id, at, wav),
            SpeechBatch::Synthesize(_) => None,
        };
        let row = SpeechJob {
            direction: Some(direction),
            engine: Some(engine.clone()),
            phase: Some(SpeechPhase::Queued),
            progress: Some(0),
            created_at: Some(at),
            updated_at: Some(at),
            voice,
            ..SpeechJob::new(id.clone(), false)
        };
        {
            let mut jobs = lock(&self.0);
            jobs.retain(|_, job| {
                !job.row.is_done || at.saturating_sub(job.row.updated_at.unwrap_or(at)) < TTL_MS
            });
            while jobs.len() >= MAX_JOBS {
                let Some(oldest) = jobs
                    .iter()
                    .filter(|(_, job)| job.row.is_done)
                    .min_by_key(|(_, job)| job.row.updated_at)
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
    ) -> Result<SpeechJob, ApiError> {
        let (id, row) = self.admit(&work)?;
        let jobs = self.clone();
        tokio::task::spawn_blocking(move || {
            jobs.advance(&id, SpeechPhase::Preparing, 0);
            let result = jobs.run_local(&id, &worker, work);
            jobs.finish(&id, result, None);
        });
        Ok(row)
    }

    fn run_local(&self, id: &str, worker: &Worker, work: SpeechBatch) -> Result<Product, String> {
        match work {
            SpeechBatch::Transcribe {
                wav,
                engine,
                preserve_audio,
                session,
            } => {
                self.advance(id, SpeechPhase::Transcribing, 0);
                let progress = |progress| {
                    if progress < 100 {
                        self.advance(id, SpeechPhase::Transcribing, progress);
                    }
                };
                worker
                    .transcribe(&engine, &wav, preserve_audio, session.as_ref(), progress)
                    .map(|result| Product::Words(result.into()))
            }
            SpeechBatch::Synthesize(request) => {
                self.advance(id, SpeechPhase::Synthesizing, 0);
                let progress = |progress| self.advance(id, SpeechPhase::Synthesizing, progress);
                let (rate, audio) = worker.synthesize(&request, progress)?;
                Ok(Product::Sound {
                    audio,
                    sample_rate: Some(rate),
                })
            }
        }
    }

    /// Run `work` on a provider engine. The provider reports no progress. When
    /// it fails and a local engine is installed, the local engine does the work;
    /// the row then names that engine and the provider error under `fallback`.
    pub(crate) fn submit_remote(
        self: &Arc<Self>,
        remote: Arc<dyn RemoteSpeech>,
        worker: Arc<Worker>,
        work: SpeechBatch,
    ) -> Result<SpeechJob, ApiError> {
        let (id, row) = self.admit(&work)?;
        let jobs = self.clone();
        tokio::spawn(async move {
            let error = match jobs.run_remote(&id, &*remote, work.clone()).await {
                Ok(done) => return jobs.finish(&id, Ok(done), None),
                Err(error) => error.message().to_owned(),
            };
            let Some(local) = local_fallback(&worker, work) else {
                return jobs.finish(&id, Err(error), None);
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
                    .unwrap_or_else(|_| Err("The local speech engine failed".into()))
                    .map_err(|local| format!("{error}; local {engine}: {local}"));
            jobs.finish(&id, result, Some(JobFallback { engine, error }));
        });
        Ok(row)
    }

    async fn run_remote(
        &self,
        id: &str,
        remote: &dyn RemoteSpeech,
        work: SpeechBatch,
    ) -> Result<Product, ApiError> {
        match work {
            SpeechBatch::Transcribe { engine, wav, .. } => {
                self.advance(id, SpeechPhase::Transcribing, 0);
                let text = remote.transcribe(engine, wav, None).await?;
                Ok(Product::Words(AsrResult::text_only(text).into()))
            }
            SpeechBatch::Synthesize(request) => {
                self.advance(id, SpeechPhase::Synthesizing, 0);
                let audio = remote.synthesize(request).await?;
                Ok(Product::Sound {
                    audio,
                    sample_rate: None,
                })
            }
        }
    }

    fn advance(&self, id: &str, phase: SpeechPhase, progress: u32) {
        self.change(id, |job| {
            job.row.phase = Some(phase);
            job.row.progress = Some(progress.into());
        });
    }

    /// End the job. `fallback` names the local engine that made the product.
    fn finish(&self, id: &str, result: Result<Product, String>, fallback: Option<JobFallback>) {
        self.change(id, |job| {
            let row = &mut job.row;
            row.is_done = true;
            let product = match result {
                Ok(product) => product,
                Err(error) => {
                    row.phase = Some(SpeechPhase::Failed);
                    row.error = Some(error);
                    return;
                }
            };
            row.phase = Some(SpeechPhase::Done);
            row.progress = Some(100);
            row.fallback = fallback;
            match product {
                Product::Words(words) => {
                    row.text = Some(words.text);
                    row.segments = words.segments;
                    row.speech_spans = words.speech_spans;
                }
                Product::Sound { audio, sample_rate } => {
                    let media_type = audio.media_type.clone();
                    row.audio = Some(JobAudio {
                        media_type: media_type.unwrap_or_else(|| "audio/wav".into()),
                        bytes: u64::try_from(audio.bytes.len()).unwrap_or(u64::MAX),
                        sample_rate: sample_rate.map(u64::from),
                    });
                    job.audio = Some(audio);
                }
            }
        });
    }

    fn change(&self, id: &str, change: impl FnOnce(&mut Job)) {
        let mut jobs = lock(&self.0);
        let Some(job) = jobs.get_mut(id) else {
            return;
        };
        change(job);
        job.row.updated_at = Some(now());
        if job.row.is_done
            && let Some(dir) = &job.record
            && let Ok(text) = serde_json::to_vec_pretty(&job.row)
        {
            fs::write(dir.join("result.json"), text).ok();
        }
        let _ = job.tx.send(job.row.clone());
    }

    pub(crate) fn row(&self, id: &str) -> Option<SpeechJob> {
        lock(&self.0).get(id).map(|job| job.row.clone())
    }

    pub(crate) fn audio(&self, id: &str) -> Option<Audio> {
        lock(&self.0).get(id).and_then(|job| job.audio.clone())
    }

    pub(crate) fn forget(&self, id: &str) {
        lock(&self.0).remove(id);
    }

    pub(crate) fn updates(&self, id: &str) -> JobUpdates {
        let state = lock(&self.0)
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
            let next = (!row.is_done).then_some((None, updates));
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
        let words = AsrResult::text_only("the last words".into());
        jobs.finish(&id, Ok(Product::Words(words.into())), None);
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
        let result: SpeechJob =
            serde_json::from_slice(&fs::read(dir.join("result.json")).expect("result"))
                .expect("json");
        assert_eq!(result.text.as_deref(), Some("the last words"));
        assert_eq!(result.phase, Some(SpeechPhase::Done));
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
