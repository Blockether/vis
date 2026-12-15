use serde_json::Value;
use std::{fs, path::Path};
use vis_gateway_core::ports::{DecisionRefusal as Error, LocalDecision};
use vis_inference_ffi::{DecisionRow, DecisionSession};
mod encode;

use encode::Encoder;
pub(crate) use encode::{Row, answer, choices, gliner, kind};

#[derive(Debug)]
pub(crate) struct Model {
    graph: DecisionSession,
    encoder: Encoder,
}

impl Model {
    pub(crate) fn open(path: &Path) -> Result<Self, Error> {
        let read = |file| fs::read(path.join(file)).map_err(|_| Error::InvalidBundle);
        let encoder = Encoder::new(
            &read("rl_agent_config.json")?,
            &read("tokenizer/tokenizer.json")?,
        )?;
        let graph = DecisionSession::open(&path.join("model.onnx")).map_err(Error::Unavailable)?;
        Ok(Self { graph, encoder })
    }

    pub(crate) fn valid_signature(&self) -> bool {
        self.graph.signature(
            &[
                "input_ids",
                "attention_mask",
                "marker_pos",
                "marker_mask",
                "qtype",
            ],
            &["logits", "act_logits"],
        )
    }

    pub(crate) fn predict(&mut self, work: LocalDecision) -> Result<Value, Error> {
        let (prepared, rows) = self.encoder.prepare(work)?;
        let rows: Vec<_> = rows
            .into_iter()
            .map(|row| DecisionRow {
                ids: row.ids,
                markers: row.markers,
                kind: row.kind,
            })
            .collect();
        let results = if rows.is_empty() {
            Vec::new()
        } else {
            self.graph
                .laya(&rows, self.encoder.pad_id())
                .map_err(Error::Unavailable)?
        };
        self.encoder.finish(
            prepared,
            results
                .into_iter()
                .map(|heads| (heads.logits, heads.actions)),
        )
    }
}
