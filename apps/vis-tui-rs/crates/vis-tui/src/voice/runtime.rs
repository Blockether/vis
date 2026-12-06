//! Run native audio and gateway I/O outside the reducer and terminal loop.

use std::sync::{
    Arc, Mutex,
    atomic::{AtomicU64, Ordering},
};
use tokio::task::JoinHandle;
use vis_tui_wire::{Client, VoiceOptions};

use super::{
    VoiceEffect, VoiceMsg, playback,
    recorder::{CaptureError, Recorder},
    recordings::{RecordingCache, temp_audio},
};

type Capture = Arc<Mutex<Option<(u64, Recorder)>>>;

#[derive(Default)]
pub struct VoiceRuntime {
    capture: Capture,
    playback: Arc<AtomicU64>,
    cache: RecordingCache,
}

impl VoiceRuntime {
    pub fn new(cache: RecordingCache) -> Self {
        Self {
            capture: Capture::default(),
            playback: Arc::default(),
            cache,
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
            VoiceEffect::Notify { .. } | VoiceEffect::Append { .. } => None,
            VoiceEffect::StopPlayback { generation } => {
                self.playback.fetch_max(generation, Ordering::AcqRel);
                None
            }
            VoiceEffect::StartCapture { id } => {
                let slot = self.capture.clone();
                Some(tokio::spawn(async move {
                    let result = tokio::task::spawn_blocking(move || {
                        let recorder = Recorder::start()?;
                        let mut capture = slot.lock().map_err(|_| anyhow::anyhow!("microphone state unavailable"))?;
                        anyhow::ensure!(capture.is_none(), "Voice recording is already running");
                        *capture = Some((id, recorder));
                        Ok(())
                    }).await.map_err(anyhow::Error::from).and_then(|r| r).map_err(|error| {
                        if let Some(cause) = error.downcast_ref::<CaptureError>() {
                            tracing::error!(target: "vis_tui::voice", reason = ?cause.reason, attempts = ?cause.attempts,
                                cpal_error = %cause.native_error, %error, "voice-recording-failed");
                        } else { tracing::error!(target: "vis_tui::voice", %error, "voice-recording-failed"); }
                        error.to_string()
                    });
                    send(VoiceMsg::CaptureStarted { id, result });
                }))
            }
            VoiceEffect::FinishCapture {
                id,
                owner,
                engine,
                transcribe,
            } => {
                let slot = self.capture.clone();
                Some(tokio::spawn(async move {
                    let result = tokio::task::spawn_blocking(move || {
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
                    match result {
                        Ok(file) => {
                            send(VoiceMsg::CaptureStopped { id, result: Ok(()) });
                            if transcribe {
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
                                send(VoiceMsg::Transcript { id, result });
                            }
                        }
                        Err(error) => send(VoiceMsg::CaptureStopped {
                            id,
                            result: Err(error.to_string()),
                        }),
                    }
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
