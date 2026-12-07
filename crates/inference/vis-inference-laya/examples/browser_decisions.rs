//! Connect the shared Laya encoder to the browser decision Worker.

#![cfg(target_arch = "wasm32")]

use serde_json::{Value, json};
use vis_core::ports::{DecisionInput, DecisionQuestion, LocalDecision, Precision, QuestionKind};
use vis_inference_laya::{Encoder, Prepared};
use wasm_bindgen::prelude::*;

/// Shared tokenizer runtime for the optional browser speech model.
#[wasm_bindgen]
pub struct BrowserSpeechTokens(tokenizers::Tokenizer);

impl std::fmt::Debug for BrowserSpeechTokens {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("BrowserSpeechTokens")
            .finish_non_exhaustive()
    }
}

#[wasm_bindgen]
impl BrowserSpeechTokens {
    #[wasm_bindgen(constructor)]
    pub fn new(config: &[u8]) -> Result<BrowserSpeechTokens, JsError> {
        tokenizers::Tokenizer::from_bytes(config)
            .map(Self)
            .map_err(|_| JsError::new("invalid-tokenizer"))
    }

    pub fn encode(&self, text: &str) -> Result<Vec<u32>, JsError> {
        self.0
            .encode(format!("{}\n", text.trim()), false)
            .map(|encoded| encoded.get_ids().to_vec())
            .map_err(|_| JsError::new("invalid-text"))
    }
}

#[wasm_bindgen]
pub struct BrowserLaya {
    encoder: Encoder,
    prepared: Option<Prepared>,
}

impl std::fmt::Debug for BrowserLaya {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("BrowserLaya").finish_non_exhaustive()
    }
}

fn text(value: &Value) -> Result<String, JsError> {
    value.as_str().map(str::to_owned).ok_or_else(invalid)
}

fn invalid() -> JsError {
    JsError::new("invalid-request")
}

fn read_work(data: &str, precision: Precision) -> Result<LocalDecision, JsError> {
    let data: Value = serde_json::from_str(data).map_err(|_| invalid())?;
    let questions = data["questions"].as_array().ok_or_else(invalid)?;
    let questions = questions
        .iter()
        .map(|question| {
            let kind = match question["kind"].as_str() {
                Some("choice") => QuestionKind::Choice,
                Some("score") => QuestionKind::Score,
                Some("noul") => QuestionKind::Noul,
                _ => return Err(invalid()),
            };
            Ok(DecisionQuestion {
                id: text(&question["id"])?,
                kind,
                instructions: text(&question["instructions"])?,
                raw_instructions: Value::Null,
                criteria: question["criteria"].clone(),
            })
        })
        .collect::<Result<_, _>>()?;
    Ok(LocalDecision {
        input: DecisionInput {
            model: text(&data["model"])?,
            state: Value::Null,
            state_text: text(&data["state"])?,
            questions,
        },
        model_ref: text(&data["model_ref"])?,
        model_id: data["model_id"].as_str().unwrap_or_default().into(),
        revision: Some(text(&data["revision"])?),
        precision,
    })
}

#[wasm_bindgen]
impl BrowserLaya {
    #[wasm_bindgen(constructor)]
    pub fn new(config: &[u8], tokenizer: &[u8]) -> Result<BrowserLaya, JsError> {
        Ok(Self {
            encoder: Encoder::new(config, tokenizer).map_err(|_| JsError::new("invalid-model"))?,
            prepared: None,
        })
    }

    pub fn prepare(&mut self, data: &str) -> Result<String, JsError> {
        self.prepared = None;
        let work = read_work(data, Precision::Int8)?;
        let (prepared, rows) = self.encoder.prepare(work).map_err(|_| invalid())?;
        self.prepared = Some(prepared);
        let rows: Vec<_> = rows
            .into_iter()
            .map(|row| json!([row.ids, row.markers, row.kind]))
            .collect();
        Ok(json!({"pad": self.encoder.pad_id(), "rows": rows}).to_string())
    }

    pub fn finish(
        &mut self,
        logits: Vec<f32>,
        actions: Vec<f32>,
        n: usize,
    ) -> Result<String, JsError> {
        let error = || JsError::new("invalid-model-output");
        let prepared = self.prepared.take().ok_or_else(error)?;
        if n == 0
            || !logits.len().is_multiple_of(n)
            || !actions.len().is_multiple_of(n)
            || logits.is_empty()
            || actions.is_empty()
        {
            return Err(error());
        }
        let heads = logits
            .chunks_exact(logits.len() / n)
            .zip(actions.chunks_exact(actions.len() / n));
        // The size comes from the same prepared batch passed to the graph.
        let heads: Vec<_> = heads.map(|(l, a)| (l.to_vec(), a.to_vec())).collect();
        self.encoder
            .finish(prepared, heads.into_iter())
            .map(|value| value.to_string())
            .map_err(|_| error())
    }
}

/// Encode GLiNER rows and return the shared decision answer.
#[wasm_bindgen]
pub struct BrowserGliner {
    encoder: vis_inference_laya::gliner::Encoder,
    prepared: Option<Prepared>,
}

impl std::fmt::Debug for BrowserGliner {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("BrowserGliner").finish_non_exhaustive()
    }
}

#[wasm_bindgen]
impl BrowserGliner {
    #[wasm_bindgen(constructor)]
    pub fn new(encoder_config: &[u8], tokenizer: &[u8]) -> Result<BrowserGliner, JsError> {
        let encoder = vis_inference_laya::gliner::Encoder::new(encoder_config, tokenizer)
            .map_err(|_| JsError::new("invalid-model"))?;
        Ok(Self {
            encoder,
            prepared: None,
        })
    }

    pub fn prepare(&mut self, data: &str) -> Result<String, JsError> {
        use vis_core::ports::DecisionRefusal;
        self.prepared = None;
        match self.encoder.prepare(read_work(data, Precision::Fp32)?) {
            Ok((prepared, rows)) => {
                self.prepared = Some(prepared);
                let rows = rows
                    .into_iter()
                    .map(|row| json!([row.ids, row.markers]))
                    .collect::<Vec<_>>();
                Ok(json!({"rows":rows}).to_string())
            }
            Err(DecisionRefusal::InputTooLong {
                input_tokens,
                max_input_tokens,
            }) => Ok(
                json!({"input_tokens":input_tokens,"max_input_tokens":max_input_tokens})
                    .to_string(),
            ),
            Err(DecisionRefusal::InvalidRequest) => Ok(json!({"invalid":true}).to_string()),
            Err(_) => Err(JsError::new("invalid-model")),
        }
    }

    pub fn finish(&mut self, heads: &str) -> Result<String, JsError> {
        let error = || JsError::new("invalid-model-output");
        let prepared = self.prepared.take().ok_or_else(error)?;
        let heads = serde_json::from_str(heads).map_err(|_| error())?;
        vis_inference_laya::gliner::Encoder::finish(prepared, heads)
            .map(|answer| json!({"answer":answer}).to_string())
            .map_err(|_| error())
    }
}
