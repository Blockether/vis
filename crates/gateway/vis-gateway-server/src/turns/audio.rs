//! Read one recording at a time from the committed turn, not from public descriptors.
use super::{NativeTurns, Run};
use serde_json::Value;
use std::{future::poll_fn, time::Duration};
use vis_engine::media::{Media, Recording, Skipped};
use vis_gateway_core::ports::{Direction, Inference, SpeechBatch};

async fn transcribe(port: &dyn Inference, wav: Vec<u8>) -> Option<Value> {
    let engine = port
        .speech_catalog(Direction::Transcribe)
        .await
        .ok()?
        .selected?;
    let job = port
        .submit(SpeechBatch::Transcribe {
            engine,
            wav,
            preserve_audio: true,
            session: None,
        })
        .await
        .ok()?;
    if job["is_done"] == true {
        return Some(job);
    }
    let id = job["id"].as_str()?.to_owned();
    let mut updates = port.job_updates(id.clone()).await.ok()?;
    while let Some(row) = poll_fn(|cx| updates.as_mut().poll_next(cx)).await {
        if row["is_done"] == true {
            let _ = port.forget_speech_job(id).await;
            return Some(row);
        }
    }
    None
}

async fn recognize(host: &NativeTurns, run: &Run, info: &vis_store::AttachmentInfo) -> Recording {
    if let Some(text) = &info.transcription {
        return Recording::Words(text.clone());
    }
    if info.transcription_status.as_deref() == Some("silent") {
        return Recording::Silent;
    }
    let store = &host.0.store;
    let job = async {
        let gateway = host.gateway()?;
        let port = gateway.services().inference.as_deref()?;
        let bytes = store.recording_bytes(info.id.clone()).await.ok()??;
        transcribe(port, bytes).await
    };
    let result = tokio::time::timeout(Duration::from_secs(120), job)
        .await
        .ok()
        .flatten()
        .filter(|row| row["error"].is_null() && row["phase"] != "failed");
    let text = result
        .as_ref()
        .and_then(|row| row["text"].as_str())
        .map(str::trim);
    let segments = result
        .as_ref()
        .and_then(|row| row.get("segments"))
        .filter(|v| v.is_array())
        .cloned();
    if let Err(error) = store
        .save_transcription(
            run.run_id.clone(),
            info.id.clone(),
            text.map(str::to_owned),
            segments,
        )
        .await
    {
        glog!(session = run.session_id; "Cannot save the recording transcript: {error:?}");
    }
    match text {
        Some("") => Recording::Silent,
        Some(words) => Recording::Words(words.into()),
        None => Recording::Unavailable,
    }
}

pub(super) async fn prepare(
    host: &NativeTurns,
    run: &Run,
    queued: Option<&str>,
    attachments: &[Value],
) -> Media {
    let mut media = Media::default();
    let mut audio = attachments
        .iter()
        .enumerate()
        .filter(|(_, row)| {
            row["native_input"] != true
                && row["media_type"]
                    .as_str()
                    .is_some_and(|s| s.starts_with("audio/"))
        })
        .peekable();
    if audio.peek().is_none() {
        return media;
    }
    let saved = host
        .0
        .store
        .recording_rows(
            run.session_id.clone(),
            run.turn_id.clone(),
            queued.map(str::to_owned),
        )
        .await
        .unwrap_or_default();
    for (position, row) in audio {
        let recording = match saved.iter().map(|a| &a.info).find(|a| {
            usize::try_from(a.position).ok() == Some(position) && a.media_type == row["media_type"]
        }) {
            Some(info) => recognize(host, run, info).await,
            None => Recording::Unavailable,
        };
        media.skipped.push(Skipped {
            label: row["filename"].as_str().unwrap_or("recording").into(),
            reason: "raw audio omitted".into(),
            recording: Some(recording),
            description: None,
        });
    }
    media
}
