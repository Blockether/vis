//! Run native audio and gateway I/O outside the reducer and terminal loop.

use std::sync::{
    Arc, Mutex,
    atomic::{AtomicU64, Ordering},
};
use tempfile::TempPath;
use tokio::task::JoinHandle;
use vis_tui_wire::{Client, VoiceOptions};

use super::{
    VoiceEffect, VoiceMsg, dictate, playback,
    recorder::{CaptureError, Recorder},
    recordings::{RecordingCache, temp_audio},
};

type Capture = Arc<Mutex<Option<(u64, Recorder)>>>;
type Dictations = Arc<Mutex<Option<Dictation>>>;

/// A running progressive transcript: the feeder thread and the chunk uploads.
struct Dictation {
    id: u64,
    control: dictate::Control,
    task: JoinHandle<dictate::Outcome>,
}

#[derive(Default)]
pub struct VoiceRuntime {
    capture: Capture,
    playback: Arc<AtomicU64>,
    cache: RecordingCache,
    dictation: Dictations,
}

impl VoiceRuntime {
    pub fn new(cache: RecordingCache) -> Self {
        Self {
            capture: Capture::default(),
            playback: Arc::default(),
            cache,
            dictation: Dictations::default(),
        }
    }

    /// Run hardware and gateway effects in dispatch order. Send replies to the app queue.
    /// Append and Notify belong to the app and must be dispatched by the caller.
    pub fn run(
        &self,
        effect: VoiceEffect,
        client: Arc<Client>,
        send: impl Fn(VoiceMsg) + Clone + Send + Sync + 'static,
    ) -> Option<JoinHandle<()>> {
        match effect {
            VoiceEffect::Notify { .. }
            | VoiceEffect::Append { .. }
            | VoiceEffect::Dictate { .. }
            | VoiceEffect::Revise { .. }
            | VoiceEffect::Submit { .. } => None,
            VoiceEffect::StopPlayback { generation } => {
                self.playback.fetch_max(generation, Ordering::AcqRel);
                None
            }
            VoiceEffect::StartCapture { id, owner, engine } => {
                let slot = self.capture.clone();
                let dictation = self.dictation.clone();
                let client = client.clone();
                Some(tokio::spawn(async move {
                    let started = tokio::task::spawn_blocking(move || {
                        let recorder = Recorder::start()?;
                        let mut capture = slot.lock().map_err(|_| anyhow::anyhow!("microphone state unavailable"))?;
                        anyhow::ensure!(capture.is_none(), "Voice recording is already running");
                        let path = recorder.path().to_path_buf();
                        *capture = Some((id, recorder));
                        Ok(path)
                    }).await.map_err(anyhow::Error::from).and_then(|r| r).map_err(|error| {
                        if let Some(cause) = error.downcast_ref::<CaptureError>() {
                            tracing::error!(target: "vis_tui::voice", reason = ?cause.reason, attempts = ?cause.attempts,
                                cpal_error = %cause.native_error, %error, "voice-recording-failed");
                        } else { tracing::error!(target: "vis_tui::voice", %error, "voice-recording-failed"); }
                        error.to_string()
                    });
                    let path = match started {
                        Ok(path) => path,
                        Err(error) => {
                            send(VoiceMsg::CaptureStarted {
                                id,
                                result: Err(error),
                            });
                            return;
                        }
                    };
                    if let Ok(mut slot) = dictation.lock()
                        && let Some(old) = slot.take()
                    {
                        old.control.stop.store(true, Ordering::Release);
                        old.task.abort();
                    }
                    let control = dictate::Control::default();
                    let task = tokio::spawn(dictate::run(
                        dictate::Request {
                            id,
                            owner,
                            engine,
                            path,
                        },
                        control.clone(),
                        client,
                        send.clone(),
                    ));
                    if let Ok(mut slot) = dictation.lock() {
                        *slot = Some(Dictation { id, control, task });
                    }
                    send(VoiceMsg::CaptureStarted { id, result: Ok(()) });
                }))
            }
            VoiceEffect::FinishCapture {
                id,
                owner,
                engine,
                transcribe,
            } => {
                let slot = self.capture.clone();
                let dictation = self.dictation.clone();
                let cache = self.cache.clone();
                Some(tokio::spawn(async move {
                    let result =
                        tokio::task::spawn_blocking(move || -> anyhow::Result<TempPath> {
                            let recorder = {
                                let mut capture = slot
                                    .lock()
                                    .map_err(|_| anyhow::anyhow!("microphone state unavailable"))?;
                                anyhow::ensure!(
                                    capture.as_ref().is_some_and(|(active, _)| *active == id),
                                    "Voice recording is not running"
                                );
                                capture.take().expect("active recorder").1
                            };
                            recorder.stop()
                        })
                        .await
                        .map_err(anyhow::Error::from)
                        .and_then(|r| r);
                    let failed = result.as_ref().err().map(ToString::to_string);
                    if let Some(error) = failed {
                        send(VoiceMsg::CaptureStopped {
                            id,
                            result: Err(error),
                        });
                    } else {
                        send(VoiceMsg::CaptureStopped { id, result: Ok(()) });
                    }
                    // Stop the stream before the fallback, so no chunk lands after the transcript.
                    let streamed = finish_dictation(&dictation, id, !transcribe).await;
                    let Ok(file) = result else {
                        return;
                    };
                    if !transcribe {
                        return;
                    }
                    // The whole file decodes in long windows instead of short standalone
                    // chunks, so its text replaces the preview built from those chunks.
                    if streamed.is_some_and(|outcome| !outcome.needs_whole_file()) {
                        send(VoiceMsg::Dictated { id, result: Ok(()) });
                        return;
                    }
                    let options = VoiceOptions {
                        engine: engine.as_deref(),
                        ..VoiceOptions::default()
                    };
                    let result = client.transcribe_audio(&owner.session_id, &file, options,
                        |job| send(VoiceMsg::JobProgress { id, job: job.clone() })).await
                        .map_err(|error| {
                            tracing::error!(target: "vis_tui::voice", audio_file = %file.display(), %error, "voice-asr-failed");
                            error.to_string()
                        });
                    if result.is_err() {
                        // Keep the audio of a recording nothing could transcribe.
                        match cache.keep(&file) {
                            Ok(path) => {
                                tracing::info!(target: "vis_tui::voice", audio_file = %path.display(), "voice-audio-kept")
                            }
                            Err(error) => {
                                tracing::warn!(target: "vis_tui::voice", %error, "voice-audio-backup-failed")
                            }
                        }
                    }
                    send(VoiceMsg::Transcript { id, result });
                }))
            }
            VoiceEffect::Play {
                id,
                session_id,
                entry,
                hint,
            } => {
                let current = self.playback_token(id);
                let cache = self.cache.clone();
                Some(tokio::spawn(async move {
                    let result = async {
                        if !current() {
                            return Ok(());
                        }
                        let file = cache.load(&client, &session_id, &entry).await?;
                        let progress = send.clone();
                        tokio::task::spawn_blocking(move || {
                            playback::play(file.path(), true, current, |played, total| {
                                let status = playback_label(&entry.filename, played, total, &hint);
                                progress(VoiceMsg::PlaybackProgress { id, status });
                            })
                        })
                        .await?
                    }
                    .await;
                    ended(send, id, result, "recording-play-failed");
                }))
            }
            VoiceEffect::Speak {
                id,
                owner,
                text,
                engine,
                voice_id,
            } => {
                let current = self.playback_token(id);
                Some(tokio::spawn(async move {
                    let result = async {
                        if !current() {
                            return Ok(());
                        }
                        let file = temp_audio("speech.wav")?;
                        let options = VoiceOptions {
                            engine: engine.as_deref(),
                            voice_id: voice_id.as_deref(),
                            ..VoiceOptions::default()
                        };
                        client
                            .synthesize_speech(&owner.session_id, &text, &file, options, |_| {})
                            .await?;
                        tokio::task::spawn_blocking(move || {
                            playback::play(&file, false, current, |_, _| {})
                        })
                        .await?
                    }
                    .await;
                    ended(send, id, result, "voice-speak-failed");
                }))
            }
        }
    }

    fn playback_token(&self, id: u64) -> impl Fn() -> bool + Send + Sync + 'static {
        let token = self.playback.clone();
        token.fetch_max(id, Ordering::AcqRel);
        move || token.load(Ordering::Acquire) == id
    }
}

impl Drop for VoiceRuntime {
    fn drop(&mut self) {
        self.playback.store(u64::MAX, Ordering::Release);
    }
}

/// Stop the dictation stream of `id` and wait until its queue is drained.
async fn finish_dictation(slot: &Dictations, id: u64, cancel: bool) -> Option<dictate::Outcome> {
    let entry = slot
        .lock()
        .ok()
        .and_then(|mut slot| slot.take())
        .filter(|entry| entry.id == id)?;
    entry.control.cancel.store(cancel, Ordering::Release);
    entry.control.stop.store(true, Ordering::Release);
    entry.task.await.ok()
}

fn ended(send: impl Fn(VoiceMsg), id: u64, result: anyhow::Result<()>, failure: &str) {
    let result = result.map_err(|error| {
        tracing::error!(target: "vis_tui::voice", %error, "{failure}");
        error.to_string()
    });
    send(VoiceMsg::PlaybackEnded { id, result });
}

pub(super) fn playback_label(title: &str, played: u64, total: Option<u64>, hint: &str) -> String {
    fn clock(seconds: u64) -> String {
        format!("{}:{:02}", seconds / 60, seconds % 60)
    }
    let mut label = format!("▶ {title}  {}", clock(played));
    if let Some(total) = total {
        label.push_str(&format!(" / {}", clock(total)));
    }
    if !hint.is_empty() {
        label.push_str(&format!("  · {hint}"));
    }
    label
}
