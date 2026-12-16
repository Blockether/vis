//! In-process D3 Edge decisions.
use crate::{edge_prompt::render, env_path};
use serde_json::{Map, Value, json};
use std::path::{Path, PathBuf};
use vis_gateway_core::ports::{DecisionRefusal, LocalDecision, QuestionKind};
use vis_inference_c::d3::{self, Kind, Model, Question};
fn library_dir() -> Result<PathBuf, DecisionRefusal> {
    if let Some(dir) = env_path("VIS_D3_LIB_DIR") {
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
fn refusal(error: d3::Error) -> DecisionRefusal {
    match error {
        d3::Error::Library => {
            DecisionRefusal::Unavailable("D3 needs libllama 1.1.1 in VIS_D3_LIB_DIR".into())
        }
        d3::Error::VisionLibrary => DecisionRefusal::Unavailable(
            "D3 images need libmtmd from the same llama.cpp build as libllama in VIS_D3_LIB_DIR"
                .into(),
        ),
        d3::Error::Model => DecisionRefusal::InvalidBundle,
        d3::Error::Invalid => DecisionRefusal::InvalidRequest,
        d3::Error::TooLong(input_tokens) => DecisionRefusal::InputTooLong {
            input_tokens,
            max_input_tokens: 16384,
        },
        d3::Error::Inference => DecisionRefusal::Unavailable("D3 evaluation failed".into()),
    }
}
pub(crate) struct Runner {
    model: Model,
}
impl Runner {
    pub(crate) fn open(dir: &Path) -> Result<Self, DecisionRefusal> {
        let model = dir.join("model.gguf");
        if !model.is_file() {
            return Err(DecisionRefusal::ModelNotInstalled);
        }
        let model = Model::open(&library_dir()?, &model).map_err(refusal)?;
        Ok(Self { model })
    }
    pub(crate) fn predict(
        &mut self,
        work: &LocalDecision,
        images: &[Vec<u8>],
        projector: Option<&Path>,
    ) -> Result<Value, DecisionRefusal> {
        if let Some(projector) = projector {
            self.model.open_projector(projector).map_err(refusal)?;
        }
        let mut answers = Map::new();
        let mut tokens = 0_u64;
        let items = &work.input.questions;
        let prompts = items
            .iter()
            .map(|q| render(&work.input, q))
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
                count: prompt.keys.len(),
            })
            .collect::<Vec<_>>();
        let predictions = self
            .model
            .eval_with_images(&questions, images)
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
pub(crate) fn images(work: &LocalDecision) -> Result<&[Vec<u8>], DecisionRefusal> {
    let input = &work.input;
    if input.images.len() > 4
        || !input.files.is_empty()
        || input
            .images
            .iter()
            .any(|bytes| !crate::liquid::valid_media(bytes, true))
        || crate::liquid::embedded_media(&input.state)
    {
        return Err(DecisionRefusal::InvalidRequest);
    }
    Ok(&input.images)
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
    // D3 reports one minus normalized entropy for categorical and ordinal answers.
    let confidence = if n > 1. {
        let entropy = -probs
            .iter()
            .filter(|&&p| p > 0.)
            .map(|p| p * p.ln())
            .sum::<f64>();
        (1. - entropy / n.ln()).clamp(0., 1.)
    } else {
        1.
    };
    Ok(match kind {
        QuestionKind::Noul => {
            let p = probabilities
                .get("true")
                .and_then(Value::as_f64)
                .ok_or(DecisionRefusal::InvalidRequest)?;
            json!({"type":"noul","noul":p,"confidence":p.max(1.-p)})
        }
        QuestionKind::Choice => {
            let choice = keys.get(best).ok_or(DecisionRefusal::InvalidRequest)?;
            json!({"type":"choice","choice":choice,"probabilities":probabilities,"confidence":confidence})
        }
        QuestionKind::Score => {
            let mut score = 0.;
            let mut legend = Map::new();
            for (i, (p, key)) in probs.iter().zip(keys).enumerate() {
                score += index(i)? * p;
                legend.insert(key.clone(), criteria[i].clone());
            }
            json!({"type":"score","score":score,"legend":legend,"probabilities":probabilities,"confidence":confidence})
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn entropy_confidence_tracks_ambiguity() {
        let keys = ["x".into(), "y".into()];
        let r = answer(
            QuestionKind::Choice,
            &Value::Null,
            &keys,
            &[0., 3.0_f32.ln()],
            1.,
        )
        .unwrap();
        assert_eq!(r["choice"], "y");
        assert!((r["confidence"].as_f64().unwrap() - 0.188722).abs() < 0.00001);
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
