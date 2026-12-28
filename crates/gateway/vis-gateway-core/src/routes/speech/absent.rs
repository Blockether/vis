use super::{
    Request, Response, SpeechDirection, SpeechEngine, SpeechModelState, SpeechModelStatus,
    SpeechVoices, answer, json, keyword, model_of, name, noun, public_engine,
};
use crate::ApiError;
use std::collections::BTreeMap;
use vis_contract::voice::SpeechVoice;

pub(super) fn engine(req: &Request, dir: SpeechDirection) -> Result<SpeechEngine, ApiError> {
    let entries: &[(&str, &str, bool)] = match dir {
        SpeechDirection::Transcribe => &[("gigaam-local", "GigaAM (local)", false)],
        SpeechDirection::Synthesize => &[("zonos3-local", "ZONOS3-Mini (local)", true)],
    };
    let id = req.query_raw("engine");
    let id = id
        .as_deref()
        .and_then(keyword)
        .or_else(|| entries.first().map(|row| row.0))
        .unwrap_or_default();
    let descriptor = |&(id, label, voice_import): &(&str, &str, bool)| SpeechEngine {
        id: id.into(),
        label: label.into(),
        voice_import,
    };
    entries
        .iter()
        .find(|row| row.0 == id)
        .map(descriptor)
        .ok_or_else(|| {
            ApiError::new(
                400,
                "unknown-engine",
                format!("unknown {} engine: {}", noun(dir), name(id)),
            )
            .extra(
                "engines",
                json!(
                    entries
                        .iter()
                        .map(descriptor)
                        .map(|row| public_engine(&row))
                        .collect::<Vec<_>>()
                ),
            )
        })
}

#[expect(
    clippy::expect_used,
    reason = "the voice catalog is embedded at build time"
)]
fn catalog() -> BTreeMap<String, Vec<SpeechVoice>> {
    let bytes =
        vis_codec::compression::decompress(include_bytes!("voices.gen.json.zst"), 128 * 1024)
            .expect("compressed built-in voice catalog");
    serde_json::from_slice(&bytes).expect("built-in voice catalog JSON")
}

pub(super) fn model(req: &Request, dir: SpeechDirection) -> Result<Response, ApiError> {
    let engine = engine(req, dir)?;
    let state = SpeechModelState::new(SpeechModelStatus::Absent);
    answer(200, model_of(engine.id, state))
}

pub(super) fn voices(req: &Request) -> Result<Response, ApiError> {
    let engine = engine(req, SpeechDirection::Synthesize)?;
    let voices = catalog().remove(&engine.id).unwrap_or_default();
    let engine = public_engine(&engine);
    answer(200, SpeechVoices { engine, voices })
}
