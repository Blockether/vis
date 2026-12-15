use ort::{session::Session, value::Tensor};
use std::path::Path;

#[derive(Debug)]
pub struct DecisionSession(Session);

#[derive(Debug)]
pub struct DecisionRow {
    pub ids: Vec<i64>,
    pub markers: Vec<i64>,
    pub kind: i64,
}

#[derive(Debug)]
pub struct Heads {
    pub logits: Vec<f32>,
    pub actions: Vec<f32>,
}

impl DecisionSession {
    pub fn open(path: &Path) -> Result<Self, String> {
        let session = Session::builder()
            .and_then(|b| b.with_intra_threads(4).map_err(Into::into))
            .and_then(|mut b| b.commit_from_file(path))
            .map_err(|_| "Cannot open the local decision graph")?;
        Ok(Self(session))
    }

    /// Check the exact names before a registry publishes an ORT bundle.
    pub fn signature(&self, inputs: &[&str], outputs: &[&str]) -> bool {
        let same = |actual: &[ort::value::Outlet], expected: &[&str]| {
            actual.len() == expected.len() && actual.iter().all(|v| expected.contains(&v.name()))
        };
        same(self.0.inputs(), inputs) && same(self.0.outputs(), outputs)
    }

    /// Evaluate GLiNER label positions. One row does not need padding.
    pub fn gliner(&mut self, row: &DecisionRow) -> Result<Vec<f32>, String> {
        let error = "The GLiNER graph failed";
        let ids = Tensor::from_array(([1, row.ids.len()], row.ids.clone())).map_err(|_| error)?;
        let mask = Tensor::from_array(([1, row.ids.len()], vec![1_i64; row.ids.len()]))
            .map_err(|_| error)?;
        let labels =
            Tensor::from_array(([1, row.markers.len()], row.markers.clone())).map_err(|_| error)?;
        let result = self.0.run(ort::inputs!["input_ids" => ids, "attention_mask" => mask, "label_indices" => labels]).map_err(|_| error)?;
        score_row(result.get("logits"))
    }

    /// Decision 2.0 scores prompt positions. D3 reads codes from the prompt alone.
    pub fn causal(&mut self, row: &DecisionRow, markers: bool) -> Result<Vec<f32>, String> {
        let error = "The local decision graph failed";
        let ids = Tensor::from_array(([1, row.ids.len()], row.ids.clone())).map_err(|_| error)?;
        let mut inputs = ort::inputs!["input_ids" => ids];
        if markers {
            let candidates = Tensor::from_array(([1, row.markers.len()], row.markers.clone()))
                .map_err(|_| error)?;
            let query = Tensor::from_array(([1], vec![row.kind])).map_err(|_| error)?;
            inputs.push(("candidate_positions".into(), candidates.into()));
            inputs.push(("query_positions".into(), query.into()));
        }
        let result = self.0.run(inputs).map_err(|_| error)?;
        score_row(result.get("logits"))
    }

    pub fn laya(&mut self, rows: &[DecisionRow], pad_id: i64) -> Result<Vec<Heads>, String> {
        let n = rows.len();
        let width = rows.iter().map(|r| r.ids.len()).max().unwrap_or_default();
        let markers = rows
            .iter()
            .map(|r| r.markers.len())
            .max()
            .unwrap_or_default();
        let mut ids = Vec::with_capacity(n * width);
        let mut attention = Vec::with_capacity(n * width);
        let mut marker_pos = Vec::with_capacity(n * markers);
        let mut marker_mask = Vec::with_capacity(n * markers);
        let mut codes = Vec::with_capacity(n);
        for (i, row) in rows.iter().enumerate() {
            ids.extend(&row.ids);
            ids.resize((i + 1) * width, pad_id);
            attention.resize(i * width + row.ids.len(), 1i64);
            attention.resize((i + 1) * width, 0);
            marker_pos.extend(&row.markers);
            marker_pos.resize((i + 1) * markers, 0);
            marker_mask.resize(i * markers + row.markers.len(), true);
            marker_mask.resize((i + 1) * markers, false);
            codes.push(row.kind);
        }
        let output = (|| {
            self.0.run(ort::inputs! {
                "input_ids" => Tensor::from_array(([n,width],ids))?,
                "attention_mask" => Tensor::from_array(([n,width],attention))?,
                "marker_pos" => Tensor::from_array(([n,markers],marker_pos))?,
                "marker_mask" => Tensor::from_array(([n,markers],marker_mask))?,
                "qtype" => Tensor::from_array(([n],codes))?,
            })
        })()
        .map_err(|_: ort::Error| "Local decision graph failed")?;
        let read = |key| -> Result<_, String> {
            let (shape, values) = output
                .get(key)
                .ok_or("Missing decision graph output")?
                .try_extract_tensor::<f32>()
                .map_err(|_| "Invalid decision graph output type")?;
            if shape.len() != 2 || shape[0] != n as i64 || n == 0 || !values.len().is_multiple_of(n)
            {
                return Err("Invalid decision graph output shape".into());
            }
            Ok(values)
        };
        let logits = read("logits")?;
        let actions = read("act_logits")?;
        Ok((0..n)
            .map(|i| Heads {
                logits: logits[i * (logits.len() / n)..(i + 1) * (logits.len() / n)].to_vec(),
                actions: actions[i * (actions.len() / n)..(i + 1) * (actions.len() / n)].to_vec(),
            })
            .collect())
    }
}

fn score_row(value: Option<&ort::value::DynValue>) -> Result<Vec<f32>, String> {
    let error = "Invalid local decision logits";
    let (shape, scores) = value
        .ok_or(error)?
        .try_extract_tensor::<f32>()
        .map_err(|_| error)?;
    if shape.len() != 2
        || shape[0] != 1
        || scores.is_empty()
        || scores.iter().any(|n| !n.is_finite())
    {
        return Err(error.into());
    }
    Ok(scores.to_vec())
}
