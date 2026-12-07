//! Run the same question as the offline native voice test.

#![cfg(target_arch = "wasm32")]

use serde_json::{Value, json};
use vis_core::ports::{DecisionInput, DecisionQuestion, LocalDecision, Precision, QuestionKind};
use vis_inference_laya::{Encoder, Prepared};
use wasm_bindgen::prelude::*;

#[wasm_bindgen]
pub struct LayaFixture {
    encoder: Encoder,
    prepared: Option<Prepared>,
    row: Value,
}

#[wasm_bindgen]
impl LayaFixture {
    #[wasm_bindgen(constructor)]
    pub fn new(config: &[u8], tokenizer: &[u8], revision: String) -> Result<LayaFixture, JsError> {
        let error = |e| JsError::new(&format!("Laya fixture: {e:?}"));
        let encoder = Encoder::new(config, tokenizer).map_err(error)?;
        let id = "laya-typed-decisions";
        let instructions = "Describe the weather.";
        let state = "A clear blue sky.";
        let (prepared, rows) = encoder
            .prepare(LocalDecision {
                input: DecisionInput {
                    model: id.into(),
                    state: json!(state),
                    state_text: state.into(),
                    questions: vec![DecisionQuestion {
                        id: "weather".into(),
                        kind: QuestionKind::Choice,
                        instructions: instructions.into(),
                        raw_instructions: json!(instructions),
                        criteria: json!(["sunny", "rainy"]),
                    }],
                },
                model_ref: id.into(),
                model_id: id.into(),
                revision: Some(revision),
                precision: Precision::Int8,
            })
            .map_err(error)?;
        let [row] = rows.as_slice() else {
            return Err(JsError::new("Expected one Laya fixture row."));
        };
        let row = json!({"input_ids":row.ids,"marker_pos":row.markers,"qtype":[row.kind]});
        Ok(Self {
            encoder,
            row,
            prepared: Some(prepared),
        })
    }

    pub fn row(&self) -> String {
        self.row.to_string()
    }

    pub fn finish(&mut self, logits: Vec<f32>, actions: Vec<f32>) -> Result<String, JsError> {
        let prepared = self
            .prepared
            .take()
            .ok_or_else(|| JsError::new("Laya result was already read."))?;
        self.encoder
            .finish(prepared, [(logits, actions)].into_iter())
            .map(|value| value.to_string())
            .map_err(|e| JsError::new(&format!("Laya fixture: {e:?}")))
    }
}

impl std::fmt::Debug for LayaFixture {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("LayaFixture").finish_non_exhaustive()
    }
}
