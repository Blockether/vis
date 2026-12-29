//! In-process Liquid decisions. Each question gets its own model evaluation.
use crate::{
    liquid_prompt::render,
    question::{self, index},
};
use serde_json::Value;
use std::path::Path;
use vis_contract::{decisions::DecisionAnswer, env::Var};
use vis_gateway_core::ports::{DecisionRefusal, LocalDecision, QuestionKind};
use vis_inference_c::d1::{self, Model, Question};
const MAX_REQUEST: usize = 8 * 1024 * 1024;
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
        let model = Model::open(
            &crate::llama::library_dir(Var::D1LibDir)?,
            &model,
            &projector,
            omni,
        )
        .map_err(refusal)?;
        Ok(Self { model, omni })
    }
    pub(crate) fn predict(
        &mut self,
        work: &LocalDecision,
        media: &[Vec<u8>],
    ) -> Result<DecisionAnswer, DecisionRefusal> {
        let items = &work.input.questions;
        let prompts = items
            .iter()
            .map(|q| render(&work.input, q, self.omni))
            .collect::<Result<Vec<_>, _>>()?;
        let questions = items
            .iter()
            .zip(&prompts)
            .map(|(q, prompt)| Question {
                kind: question::native(q.kind),
                parts: &prompt.parts,
                labels: &prompt.labels,
                count: prompt.keys.len(),
            })
            .collect::<Vec<_>>();
        let predictions = self
            .model
            .eval(&questions, media, !work.input.files.is_empty())
            .map_err(refusal)?;
        let labels = prompts.into_iter().map(|prompt| prompt.keys);
        question::reply(work, labels, &predictions, confidence)
    }
}
/// D1 compares a choice with a blind guess, and a score with the spread of an even scale.
fn confidence(kind: QuestionKind, probs: &[f64], best: usize) -> Result<f64, DecisionRefusal> {
    let n = index(probs.len())?;
    if kind == QuestionKind::Score {
        let mut distance = 0.;
        let mut baseline = 0.;
        for (i, p) in probs.iter().enumerate() {
            distance += index(i.abs_diff(best))? * p;
            baseline += (index(i)? - (n - 1.) / 2.).abs() / n;
        }
        return Ok((1. - distance / baseline).max(0.));
    }
    if n == 1. {
        return Ok(1.);
    }
    let uniform = 1. / n;
    let peak = probs.get(best).ok_or(DecisionRefusal::InvalidRequest)?;
    Ok(((peak - uniform) / (1. - uniform)).max(0.))
}
pub(crate) fn media(work: &LocalDecision) -> Result<&[Vec<u8>], DecisionRefusal> {
    let input = &work.input;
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

pub(crate) fn valid_media(bytes: &[u8], image: bool) -> bool {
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

pub(crate) fn embedded_media(state: &Value) -> bool {
    // Upstream also extracts media from OpenAI-style message parts in the state.
    state
        .get("messages")
        .unwrap_or(state)
        .as_array()
        .is_some_and(|messages| {
            messages.iter().any(|msg| {
                msg.get("content")
                    .and_then(Value::as_array)
                    .is_some_and(|parts| {
                        parts.iter().any(|part| {
                            matches!(
                                part.get("type").and_then(Value::as_str),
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
    use crate::question::answer;
    use serde_json::json;
    use vis_gateway_core::ports::{DecisionInput, DecisionQuestion, Precision};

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
        let scale = json!(["low", "high"]);
        let get = |kind| json!(answer(kind, &scale, &keys, &logits, 1., confidence).unwrap());
        assert_eq!(get(QuestionKind::Noul)["noul"], 0.5);
        assert_eq!(get(QuestionKind::Choice)["confidence"], 0.0);
        assert_eq!(get(QuestionKind::Score)["score"], 0.5);
    }
}
