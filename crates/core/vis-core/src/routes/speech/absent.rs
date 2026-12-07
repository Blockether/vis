use super::{
    Direction, Request, Response, SpeechEngine, Value, json, keyword, name, noun, public_engine,
};
use crate::ApiError;

pub(super) fn engine(req: &Request, dir: Direction) -> Result<SpeechEngine, ApiError> {
    let entries: &[(&str, &str, bool)] = match dir {
        Direction::Transcribe => &[
            ("parakeet-local", "Parakeet (local)", false),
            ("vibevoice-asr-local", "VibeVoice ASR (local)", false),
        ],
        Direction::Synthesize => &[
            ("piper-local", "Piper (local)", false),
            ("pocket-tts-local", "Pocket TTS (local)", true),
            ("vibevoice-local", "VibeVoice (local)", false),
            ("qwen3-tts-local", "Qwen3-TTS (local)", true),
        ],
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
fn catalog() -> Value {
    let bytes =
        vis_codec::compression::decompress(include_bytes!("voices.gen.json.zst"), 128 * 1024)
            .expect("compressed built-in voice catalog");
    serde_json::from_slice(&bytes).expect("built-in voice catalog JSON")
}

pub(super) fn model(req: &Request, dir: Direction) -> Result<Response, ApiError> {
    let engine = engine(req, dir)?;
    let mut reply = json!({"engine":engine.id,"status":"absent"});
    if dir == Direction::Synthesize
        && let Some(id) = req.query_str("voice_id")
    {
        if engine.id == "piper-local" {
            let voices = catalog();
            let voices = voices["piper-local"]
                .as_array()
                .map(Vec::as_slice)
                .unwrap_or_default();
            if !voices.iter().any(|voice| voice["id"] == id) {
                reply["status"] = json!("failed");
                reply["error"] = json!(format!("No piper voice named {}", json!(id)));
            }
        } else if engine.id != "qwen3-tts-local" {
            // These engines have no per-voice model readiness callback.
            reply["status"] = json!("ready");
        }
    }
    Ok(Response::json(200, &reply))
}

pub(super) fn voices(req: &Request) -> Result<Response, ApiError> {
    let engine = engine(req, Direction::Synthesize)?;
    Ok(Response::json(
        200,
        &json!({"engine":public_engine(&engine),"voices":catalog()[&engine.id]}),
    ))
}
