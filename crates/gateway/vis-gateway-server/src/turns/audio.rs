//! Read one recording at a time from the committed turn, not from public descriptors.
use super::{NativeTurns, Run, TurnPolicy, driver::CallRequest};
use crate::store::Untold;
use serde_json::json;
use std::{collections::BTreeMap, future::poll_fn, sync::Arc, time::Duration};
use vis_codec::lock::Lock;
use vis_contract::{
    event::TurnFile,
    voice::{SpeechDirection, SpeechJob, SpeechPhase},
};
use vis_engine::media::{Media, Recording, Skipped};
use vis_gateway_core::ports::{Inference, SpeechBatch};
use vis_llm_providers::canonical::{Content, Message};

async fn transcribe(port: &dyn Inference, wav: Vec<u8>) -> Option<SpeechJob> {
    let engine = port
        .speech_catalog(SpeechDirection::Transcribe)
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
    if job.is_done {
        return Some(job);
    }
    let mut updates = port.job_updates(job.id.clone()).await.ok()?;
    while let Some(row) = poll_fn(|cx| updates.as_mut().poll_next(cx)).await {
        if row.is_done {
            let _ = port.forget_speech_job(job.id).await;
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
        .filter(|row| row.error.is_none() && row.phase != Some(SpeechPhase::Failed));
    let text = result.as_ref().and_then(|row| row.text.as_deref());
    let text = text.map(str::trim);
    let segments = result.as_ref().and_then(|row| row.segments.as_ref());
    let segments = segments.map(|segments| json!(segments));
    if let Err(error) = store
        .save_transcription(
            vis_store::TurnStateId::new(run.run_id.as_str()),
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
    attachments: &[TurnFile],
) -> Media {
    let mut media = Media::default();
    let audio: Vec<_> = attachments
        .iter()
        .enumerate()
        .filter(|(_, row)| {
            let media_type = row.media_type.as_deref();
            row.native_input != Some(true) && media_type.is_some_and(|s| s.starts_with("audio/"))
        })
        .collect();
    if audio.is_empty() {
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
            usize::try_from(a.position).ok() == Some(position)
                && row.media_type.as_deref() == Some(a.media_type.as_str())
        }) {
            Some(info) => recognize(host, run, info).await,
            None => Recording::Unavailable,
        };
        let label = row.filename.as_deref().unwrap_or("recording");
        media.skipped.push(Skipped::sound(label.into(), recording));
    }
    media
}

/// The old recordings that the turn sends again as base64, by id. `None` when the store has
/// no bytes.
pub(super) type Sounds = Lock<BTreeMap<String, Option<Arc<str>>>>;

/// The bytes of all recordings of a request in base64, as for pictures.
const MAX_BASE64_BYTES: usize = 8 * 1024 * 1024;

fn untold(message: &Message) -> impl Iterator<Item = Untold<'_>> {
    let parts = message.parts.iter();
    parts.filter_map(|part| Untold::read(&part.content))
}

/// Load the sounds that the model of this request accepts, the newest first.
async fn load(policy: &TurnPolicy, messages: &[Message]) -> BTreeMap<String, Arc<str>> {
    let wanted: Vec<String> = messages
        .iter()
        .rev()
        .flat_map(untold)
        .filter(|sound| (policy.accepts_audio)(sound.media_type))
        .map(|sound| sound.id.to_owned())
        .collect();
    let mut left = MAX_BASE64_BYTES;
    let mut heard = BTreeMap::new();
    for id in wanted {
        let known = policy.sounds.lock().get(&id).cloned();
        let sound = if let Some(sound) = known {
            sound
        } else {
            let bytes = policy.host.0.store.recording_bytes(id.clone()).await;
            let bytes = bytes.ok().flatten().filter(|bytes| !bytes.is_empty());
            let sound = bytes.map(|bytes| vis_codec::base64::base64_encode(&bytes).into());
            policy.sounds.lock().insert(id.clone(), sound.clone());
            sound
        };
        if let Some(sound) = sound
            && let Some(rest) = left.checked_sub(sound.len())
        {
            left = rest;
            heard.insert(id, sound);
        }
    }
    heard
}

/// Put the sound of the old recordings into `request`. A model that does not hear gets the
/// words of the first request, that there is no transcript.
pub(super) async fn replay(policy: &TurnPolicy, request: &mut CallRequest) {
    let mut messages = request.request.messages.iter();
    if !messages.any(|m| untold(m).next().is_some()) {
        return;
    }
    let heard = load(policy, &request.request.messages).await;
    for message in &mut request.request_mut().messages {
        if untold(message).next().is_none() {
            continue;
        }
        let mut lost = Media::default();
        message.parts.retain_mut(|part| {
            let Some(old) = Untold::read(&part.content) else {
                return true;
            };
            let Some(sound) = heard.get(old.id) else {
                let label = old.label.to_owned();
                let row = Skipped::sound(label, Recording::Unavailable);
                lost.skipped.push(row);
                return false;
            };
            part.content = Content::Audio {
                media_type: old.media_type.to_owned(),
                data: sound.to_string(),
            };
            true
        });
        lost.attach(message);
    }
    // The settled history has the ids, not the sound.
    request.history = None;
}
