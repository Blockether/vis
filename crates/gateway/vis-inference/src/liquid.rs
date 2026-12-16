//! In-process Liquid decisions. Each question gets its own model evaluation.
use crate::{env_path, liquid_prompt::render};
use serde_json::{Map, Value, json};
use std::path::{Path, PathBuf};
use vis_gateway_core::ports::{DecisionRefusal, LocalDecision, Precision, QuestionKind};
use vis_inference_c::d1::{self, Kind, Model, Question};
const MAX_REQUEST: usize = 8 * 1024 * 1024;
fn library_dir() -> Result<PathBuf, DecisionRefusal> {
    if let Some(dir) = env_path("VIS_D1_LIB_DIR") {
        return Ok(dir);
    }
    let exe = std::env::current_exe().map_err(|_| DecisionRefusal::InvalidBundle)?;
    let dir = exe.with_file_name("inference");
    #[cfg(target_os = "macos")]
    if !dir.is_dir() {
        return Ok(PathBuf::from(if cfg!(target_arch = "aarch64") {
            "/opt/homebrew/opt/llama.cpp/lib"
        } else {
            "/usr/local/opt/llama.cpp/lib"
        }));
    }
    Ok(dir)
}
fn refusal(error: d1::Error) -> DecisionRefusal {
    match error {
        d1::Error::Library => DecisionRefusal::Unavailable(
            "D1 needs matching libllama and libmtmd libraries in VIS_D1_LIB_DIR".into(),
        ),
        d1::Error::Model => DecisionRefusal::InvalidBundle,
        d1::Error::Invalid => DecisionRefusal::InvalidRequest,
        d1::Error::TooLong(input_tokens) => DecisionRefusal::InputTooLong {
            input_tokens,
            max_input_tokens: 16384,
        },
        d1::Error::Inference => DecisionRefusal::Unavailable("D1 evaluation failed".into()),
    }
}
pub(crate) struct Runner {
    model: Model,
    omni: bool,
}
impl Runner {
    pub(crate) fn open(dir: &Path, omni: bool) -> Result<Self, DecisionRefusal> {
        let model = dir.join("model.gguf");
        let projector = dir.join("mmproj.gguf");
        if !model.is_file() || !projector.is_file() {
            return Err(DecisionRefusal::ModelNotInstalled);
        }
        let model = Model::open(&library_dir()?, &model, &projector, omni).map_err(refusal)?;
        Ok(Self { model, omni })
    }
    pub(crate) fn predict(&mut self, work: &LocalDecision) -> Result<Value, DecisionRefusal> {
        let media = media(work)?;
        let mut answers = Map::new();
        let mut tokens = 0_u64;
        let items = &work.input.questions;
        let prompts = items
            .iter()
            .map(|q| render(&work.input, q, self.omni))
            .collect::<Result<Vec<_>, _>>()?;
        let questions = items
            .iter()
            .zip(&prompts)
            .map(|(q, prompt)| Question {
                kind: match q.kind {
                    QuestionKind::Choice => Kind::Choice,
                    QuestionKind::Score => Kind::Score,
                    QuestionKind::Noul => Kind::Noul,
                },
                parts: &prompt.parts,
                labels: &prompt.labels,
                count: prompt.keys.len(),
            })
            .collect::<Vec<_>>();
        let predictions = self
            .model
            .eval(&questions, media, !work.input.files.is_empty())
            .map_err(refusal)?;
        for ((q, prompt), prediction) in items.iter().zip(prompts).zip(predictions) {
            tokens = tokens.saturating_add(prediction.tokens);
            let value = answer(
                q.kind,
                &q.criteria,
                &prompt.keys,
                &prediction.logits,
                prediction.temperature,
            )?;
            if answers.insert(q.id.clone(), value).is_some() {
                return Err(DecisionRefusal::InvalidRequest);
            }
        }
        Ok(json!({
            "model": work.model_id,
            "routing": {"model": work.input.model, "model_ref": work.model_ref,
                        "revision": work.revision, "precision": "int8"},
            "answers": answers,
            "usage": {"input_tokens": tokens, "output_tokens": 0},
        }))
    }
}
fn answer(
    kind: QuestionKind,
    criteria: &Value,
    keys: &[String],
    logits: &[f32],
    temperature: f32,
) -> Result<Value, DecisionRefusal> {
    let (best, &peak) = logits
        .iter()
        .enumerate()
        .rev()
        .max_by(|a, b| a.1.total_cmp(b.1))
        .ok_or(DecisionRefusal::InvalidRequest)?;
    let max = f64::from(peak);
    let mut probs = logits
        .iter()
        .map(|&v| ((f64::from(v) - max) / f64::from(temperature)).exp())
        .collect::<Vec<_>>();
    let total = probs.iter().sum::<f64>();
    for p in &mut probs {
        *p /= total;
    }
    let probabilities = keys
        .iter()
        .cloned()
        .zip(probs.iter().map(|p| json!(p)))
        .collect::<Map<_, _>>();
    let index = |i| {
        u16::try_from(i)
            .map(f64::from)
            .map_err(|_| DecisionRefusal::InvalidRequest)
    };
    let n = index(probs.len())?;
    Ok(match kind {
        QuestionKind::Noul => {
            let p = probabilities
                .get("true")
                .and_then(Value::as_f64)
                .ok_or(DecisionRefusal::InvalidRequest)?;
            json!({"type":"noul","noul":p,"confidence":p.max(1.-p)})
        }
        QuestionKind::Choice => {
            let uniform = 1. / n;
            let choice = keys.get(best).ok_or(DecisionRefusal::InvalidRequest)?;
            let confidence = if n == 1. {
                1.
            } else {
                ((1. / total - uniform) / (1. - uniform)).max(0.)
            };
            json!({"type":"choice","choice":choice,"probabilities":probabilities,"confidence":confidence})
        }
        QuestionKind::Score => {
            let mut score = 0.;
            let mut distance = 0.;
            let mut baseline = 0.;
            let mut legend = Map::new();
            for (i, (p, key)) in probs.iter().zip(keys).enumerate() {
                score += index(i)? * p;
                distance += index(i.abs_diff(best))? * p;
                baseline += (index(i)? - (n - 1.) / 2.).abs() / n;
                legend.insert(key.clone(), criteria[i].clone());
            }
            json!({"type":"score","score":score,"legend":legend,"probabilities":probabilities,"confidence":(1.-distance/baseline).max(0.)})
        }
    })
}
fn media(work: &LocalDecision) -> Result<&[Vec<u8>], DecisionRefusal> {
    let input = &work.input;
    if work.precision != Precision::Int8 {
        return Err(DecisionRefusal::UnknownArtifact);
    }
    if input.images.len() > 4
        || input.files.len() > 1
        || (!input.files.is_empty()
            && (work.model_id != "d1-omni-600M" || !input.images.is_empty()))
        || input.images.iter().any(|bytes| !valid_media(bytes, true))
        || input.files.iter().any(|bytes| !valid_media(bytes, false))
        || embedded_media(&input.state)
    {
        return Err(DecisionRefusal::InvalidRequest);
    }
    Ok(if input.files.is_empty() {
        &input.images
    } else {
        &input.files
    })
}

fn valid_media(bytes: &[u8], image: bool) -> bool {
    if bytes.len() > MAX_REQUEST / 4 * 3 {
        return false;
    }
    // The native reader sniffs bytes and treats images and files as aliases.
    if image {
        bytes.starts_with(b"\x89PNG\r\n\x1a\n") || bytes.starts_with(b"\xff\xd8\xff")
    } else {
        bytes.starts_with(b"RIFF") && bytes.get(8..).is_some_and(|tail| tail.starts_with(b"WAVE"))
    }
}

fn embedded_media(state: &Value) -> bool {
    // Upstream also extracts media from OpenAI-style message parts in the state.
    state
        .get("messages")
        .unwrap_or(state)
        .as_array()
        .is_some_and(|messages| {
            messages.iter().any(|msg| {
                msg["content"].as_array().is_some_and(|parts| {
                    parts.iter().any(|part| {
                        matches!(
                            part["type"].as_str(),
                            Some("image_url" | "input_audio" | "video_url")
                        )
                    })
                })
            })
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::ports::{DecisionInput, DecisionQuestion};

    fn work(kind: QuestionKind, criteria: Value) -> LocalDecision {
        LocalDecision {
            model_ref: "d1-omni-600M".into(),
            model_id: "d1-omni-600M".into(),
            revision: Some("pinned".into()),
            precision: Precision::Int8,
            input: DecisionInput {
                model: "d1-omni-600M".into(),
                state: json!({"message": "hello"}),
                images: Vec::new(),
                files: Vec::new(),
                questions: vec![DecisionQuestion {
                    id: "test".into(),
                    kind,
                    instructions: json!("Decide."),
                    criteria,
                }],
            },
        }
    }

    #[test]
    fn audio_cannot_bypass_media_policy() {
        let mut work = work(QuestionKind::Noul, Value::Null);
        let wav = "data:audio/wav;base64,UklGRgAAAABXQVZF";
        work.input.files = vec![b"RIFF\0\0\0\0WAVE".to_vec()];
        work.input.state = Value::Null;
        assert_eq!(media(&work), Ok(work.input.files.as_slice()));
        work.input.images = vec![b"\x89PNG\r\n\x1a\n".to_vec()];
        assert_eq!(media(&work), Err(DecisionRefusal::InvalidRequest));
        work.input.images.clear();
        work.model_id = "d1-3B".into();
        assert_eq!(media(&work), Err(DecisionRefusal::InvalidRequest));
        work.input.files.clear();
        work.input.state = json!({"messages": [{"content": [{"type": "input_audio", "input_audio": {"data": wav}}]}]});
        assert_eq!(media(&work), Err(DecisionRefusal::InvalidRequest));
        work.input.state = json!("sample");
        work.input.images = vec![b"RIFF\0\0\0\0WAVE".to_vec()];
        assert_eq!(media(&work), Err(DecisionRefusal::InvalidRequest));
    }

    #[test]
    fn media_borrows_images_in_order() {
        let mut work = work(QuestionKind::Noul, Value::Null);
        assert!(media(&work).unwrap().is_empty());
        work.input.images = vec![b"\x89PNG\r\n\x1a\n".to_vec(), b"\xff\xd8\xff".to_vec()];
        let images = media(&work).unwrap();
        assert!(std::ptr::eq(images, work.input.images.as_slice()));
        work.input.images.resize(5, b"\xff\xd8\xff".to_vec());
        assert_eq!(media(&work), Err(DecisionRefusal::InvalidRequest));
    }

    #[test]
    fn calibrated_answers() {
        let keys = ["false".into(), "true".into()];
        let logits = [1000., 1000.];
        let get = |kind| answer(kind, &json!(["low", "high"]), &keys, &logits, 1.).unwrap();
        assert_eq!(get(QuestionKind::Noul)["noul"], 0.5);
        assert_eq!(get(QuestionKind::Choice)["confidence"], 0.0);
        assert_eq!(get(QuestionKind::Score)["score"], 0.5);
    }
}
