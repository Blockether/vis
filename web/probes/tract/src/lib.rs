use std::io::Cursor;
use tract_onnx::prelude::*;
use wasm_bindgen::prelude::*;

fn infer(bytes: &[u8]) -> TractResult<Vec<f32>> {
    let phonemes = [1i64, 0, 20, 0, 59, 0, 24, 0, 27, 0, 100, 0, 10, 0, 2];
    let ids = Tensor::from_shape(&[1, phonemes.len()], &phonemes)?;
    let lengths = Tensor::from_shape(&[1], &[phonemes.len() as i64])?;
    let scales = Tensor::from_shape(&[3], &[0.667f32, 1.0, 0.8])?;
    let model = onnx()
        .model_for_read(&mut Cursor::new(bytes))?
        .with_input_fact(
            0,
            InferenceFact::dt_shape(i64::datum_type(), tvec!(1, phonemes.len() as i64)),
        )?
        .with_input_fact(1, InferenceFact::dt_shape(i64::datum_type(), tvec!(1)))?
        .with_input_fact(2, InferenceFact::dt_shape(f32::datum_type(), tvec!(3)))?
        .into_optimized()?
        .into_runnable()?;
    let result = model.run(tvec!(ids.into(), lengths.into(), scales.into()))?;
    let samples: Vec<_> = result[0]
        .to_plain_array_view::<f32>()?
        .iter()
        .copied()
        .collect();
    if !(1..=220_500).contains(&samples.len())
        || samples.iter().any(|v| !v.is_finite())
        || !samples.iter().any(|v| v.abs() > 0.001)
    {
        return Err(TractError::msg("Unexpected Piper waveform."));
    }
    Ok(samples)
}

#[wasm_bindgen]
pub fn piper(bytes: &[u8]) -> Result<Vec<f32>, JsError> {
    infer(bytes).map_err(|error| JsError::new(&format!("{error:#}")))
}
