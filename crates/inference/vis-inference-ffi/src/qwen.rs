//! Run the pinned Qwen talker and codec graphs. Cache tensors stay in ORT.

use crate::graph::{session, uniform};
use ort::{
    session::{Session, SessionInputValue},
    value::{DynValue, Tensor},
};
use std::path::Path;

const H: usize = 2048;
const W: usize = 16;
const VOCAB: usize = 3072;
const FRAME: usize = 1920;
const ERROR: &str = "The Qwen3-TTS graph failed";
type Codes = [i64; W];

#[derive(Debug)]
pub struct Qwen {
    talker: Cache,
    text: Session,
    codec: Session,
    residual: Session,
    decoder: Session,
    predictor: Predictor,
}

#[derive(Debug)]
enum Predictor {
    Custom(Session),
    Base(Box<Base>),
}

#[derive(Debug)]
struct Base {
    step: Cache,
    group: Session,
    speaker: Session,
    encoder: Session,
}

#[derive(Debug)]
pub struct QwenReference {
    speaker: Vec<f32>,
    tokens: Vec<i64>,
    codes: Vec<Codes>,
    steps: Vec<f32>,
}

#[derive(Debug)]
pub struct QwenChunk<'a> {
    pub text: &'a [i64],
    pub codec: &'a [i64],
    pub speaker_row: usize,
    pub special: [i64; 3],
    pub eos: usize,
    pub limit: usize,
}

#[derive(Debug)]
struct Cache {
    graph: Session,
    names: Vec<String>,
    offset: usize,
}

impl Cache {
    fn open(dir: &Path, file: &str, inputs: usize, outputs: usize) -> Result<Self, String> {
        let graph = session(dir, file).map_err(|e| format!("Cannot open {file}: {e}"))?;
        let names = graph
            .inputs()
            .get(inputs..)
            .ok_or(ERROR)?
            .iter()
            .map(|n| n.name().to_owned())
            .collect::<Vec<_>>();
        if names.len() + outputs > graph.outputs().len() {
            eprintln!(
                "{file}: {} cache inputs and {} total outputs",
                names.len(),
                graph.outputs().len()
            );
            return Err("The Qwen3-TTS cache layout does not match".into());
        }
        Ok(Self {
            graph,
            names,
            offset: outputs,
        })
    }

    fn run<'a>(
        &'a mut self,
        inputs: Vec<(&'a str, SessionInputValue<'a>)>,
        last: &'a [DynValue],
    ) -> Result<Vec<DynValue>, String> {
        let empty = Tensor::<f32>::new(&ort::memory::Allocator::default(), [1usize, 8, 0, 128])
            .map_err(|_| "Cannot allocate the empty Qwen3-TTS cache")?;
        let mut feeds = Vec::with_capacity(inputs.len() + self.names.len());
        feeds.extend(inputs);
        for (i, name) in self.names.iter().enumerate() {
            let value = if last.is_empty() {
                (&empty).into()
            } else {
                (&last[self.offset + i]).into()
            };
            feeds.push((name, value));
        }
        let rows = self.graph.run(feeds).map_err(|e| format!("{ERROR}: {e}"))?;
        Ok(rows.into_iter().map(|(_, value)| value).collect())
    }
}

impl Qwen {
    pub fn open(dir: &Path, shared: &Path, export: Option<&Path>) -> Result<Self, String> {
        let open = |path, name| session(path, name).map_err(|e| format!("Cannot open {name}: {e}"));
        let exported = export.unwrap_or(dir);
        Ok(Self {
            talker: Cache::open(exported, "talker_cache.onnx", 3, 2)?,
            text: open(exported, "text_embed.onnx")?,
            codec: open(dir, "codec_embed.onnx")?,
            residual: open(dir, "residual_embed.onnx")?,
            decoder: open(shared, "tok_decoder.onnx")?,
            predictor: match export {
                None => Predictor::Custom(open(dir, "code_predictor_loop.onnx")?),
                Some(path) => Predictor::Base(Box::new(Base {
                    step: Cache::open(path, "code_predictor_step.onnx", 2, 1)?,
                    group: open(path, "code_predictor_embed.onnx")?,
                    speaker: open(dir, "speaker_encoder.onnx")?,
                    encoder: open(dir, "tok_encoder.onnx")?,
                })),
            },
        })
    }

    pub fn reference(&mut self, pcm: Vec<f32>, tokens: Vec<i64>) -> Result<QwenReference, String> {
        let Predictor::Base(base) = &mut self.predictor else {
            return Err(ERROR.into());
        };
        if pcm.is_empty() || pcm.len() > 30 * 24000 + 1 {
            return Err("Invalid Qwen3-TTS reference length".into());
        }
        let audio = Tensor::from_array(([1, pcm.len()], pcm.clone())).map_err(|_| ERROR)?;
        let name = base.speaker.inputs()[0].name().to_owned();
        let speaker = first_floats(&mut base.speaker, vec![(&name, (&audio).into())])?;
        if speaker.len() != H {
            return Err(ERROR.into());
        }
        let mut codes = Vec::new();
        let mut steps = Vec::new();
        if !tokens.is_empty() {
            let n = pcm.len().div_ceil(FRAME);
            for i in (0..n).step_by(12) {
                let mut window = vec![0.0; 24000];
                let source = &pcm[i * FRAME..pcm.len().min(i * FRAME + 24000)];
                window[..source.len()].copy_from_slice(source);
                let audio = Tensor::from_array(([1, 1, 24000], window)).map_err(|_| ERROR)?;
                let out = base
                    .encoder
                    .run(ort::inputs!["audio" => audio])
                    .map_err(|_| ERROR)?;
                let (_, rows) = out[0].try_extract_tensor::<i64>().map_err(|_| ERROR)?;
                codes.extend(
                    rows.as_chunks::<W>()
                        .0
                        .iter()
                        .copied()
                        .take((n - i).min(12)),
                );
            }
            if codes.len() != n {
                return Err(ERROR.into());
            }
            let ids =
                Tensor::from_array(([n, W], codes.iter().flatten().copied().collect::<Vec<_>>()))
                    .map_err(|_| ERROR)?;
            let name = self.residual.inputs()[0].name().to_owned();
            steps = first_floats(&mut self.residual, vec![(&name, (&ids).into())])?;
            if steps.len() != n * H {
                return Err(ERROR.into());
            }
        }
        Ok(QwenReference {
            speaker,
            codes,
            tokens,
            steps,
        })
    }

    pub fn speak(
        &mut self,
        chunk: QwenChunk<'_>,
        reference: Option<&QwenReference>,
        seed: &mut u64,
        mut progress: impl FnMut(usize),
    ) -> Result<Vec<f32>, String> {
        if !(8..=4096).contains(&chunk.text.len())
            || !(3..=8).contains(&chunk.codec.len())
            || chunk.eos >= VOCAB
            || chunk.limit > 2048
        {
            return Err("Invalid Qwen3-TTS prompt".into());
        }
        let (inputs, pad) = self
            .prefill(&chunk, reference)
            .map_err(|e| format!("Qwen prefill: {e}"))?;
        let rows = inputs.len() / H;
        let mut positions = (0..rows as i64).cycle().take(3 * rows).collect::<Vec<_>>();
        let mut last = talk(&mut self.talker, inputs, rows, rows, positions, &[])?;
        let mut history = Vec::new();
        let mut frames = Vec::new();
        let mut code = first_code(&last[0], &history, chunk.eos, seed)
            .map_err(|e| format!("Qwen first code: {e}"))?;
        while code != chunk.eos && frames.len() < chunk.limit {
            let hidden = floats(&last[1]).map_err(|_| "Invalid Qwen3-TTS talker hidden state")?;
            let row = hidden
                .get(hidden.len().saturating_sub(H)..)
                .filter(|r| r.len() == H)
                .ok_or(ERROR)?;
            let frame = match &mut self.predictor {
                Predictor::Custom(graph) => predict(graph, row, code, seed),
                Predictor::Base(base) => base.predict(&mut self.codec, row, code, seed),
            }
            .map_err(|e| format!("Qwen codec predictor: {e}"))?;
            if frames.len() % 25 == 0 {
                progress(frames.len());
            }
            frames.push(frame);
            history.push(code);
            let embed =
                embed(&mut self.residual, &frame).map_err(|e| format!("Qwen residual: {e}"))?;
            let next = embed.into_iter().zip(&pad).map(|(a, b)| a + b).collect();
            let at = rows + frames.len() - 1;
            positions = vec![at as i64; 3];
            last = talk(&mut self.talker, next, 1, at + 1, positions, &last)?;
            code = first_code(&last[0], &history, chunk.eos, seed)
                .map_err(|_| "Invalid Qwen3-TTS talker logits")?;
        }
        self.decode(frames, reference.map_or(&[][..], |r| r.codes.as_slice()))
            .map_err(|e| format!("Qwen audio decoder: {e}"))
    }

    fn prefill(
        &mut self,
        chunk: &QwenChunk<'_>,
        reference: Option<&QwenReference>,
    ) -> Result<(Vec<f32>, Vec<f32>), String> {
        let text = embed(&mut self.text, chunk.text).map_err(|e| format!("text: {e}"))?;
        let special = embed(&mut self.text, &chunk.special).map_err(|e| format!("special: {e}"))?;
        let mut codec = embed(&mut self.codec, chunk.codec).map_err(|e| format!("codec: {e}"))?;
        let n = chunk.codec.len();
        if text.len() != chunk.text.len() * H || special.len() != 3 * H || codec.len() != n * H {
            return Err(ERROR.into());
        }
        if let Some(r) = reference {
            row_mut(&mut codec, chunk.speaker_row)
                .ok_or(ERROR)?
                .copy_from_slice(&r.speaker);
        }
        let mut out = text[..3 * H].to_vec();
        for j in 0..n - 1 {
            add(
                &mut out,
                row(&special, if j < n - 2 { 2 } else { 0 }),
                row(&codec, j),
            );
        }
        if let Some(r) = reference.filter(|r| !r.tokens.is_empty()) {
            let refs = embed(&mut self.text, &r.tokens)?;
            for r in refs.as_chunks::<H>().0 {
                add(&mut out, r, row(&codec, n - 2));
            }
        }
        for i in 0..chunk.text.len() - 8 {
            add(&mut out, row(&text, 3 + i), row(&codec, n - 2));
        }
        add(&mut out, row(&special, 1), row(&codec, n - 2));
        add(&mut out, row(&special, 2), row(&codec, n - 1));
        if let Some(r) = reference {
            for step in r.steps.as_chunks::<H>().0 {
                add(&mut out, step, row(&special, 2));
            }
        }
        Ok((out, special[2 * H..].to_vec()))
    }

    fn decode(&mut self, frames: Vec<Codes>, reference: &[Codes]) -> Result<Vec<f32>, String> {
        const WINDOW: usize = 240;
        const CONTEXT: usize = 72;
        let before = reference.len().min(CONTEXT);
        let n = before + frames.len();
        let mut samples = vec![0.0; frames.len() * FRAME];
        if samples.is_empty() {
            return Ok(samples);
        }
        let codes: Vec<i64> = reference[reference.len() - before..]
            .iter()
            .chain(&frames)
            .flatten()
            .copied()
            .collect();
        for start in (0..n).step_by(WINDOW) {
            let from = start.saturating_sub(CONTEXT);
            let end = n.min(start + WINDOW);
            let keep = start.max(before);
            let input = Tensor::from_array(([1, end - from, W], codes[from * W..end * W].to_vec()))
                .map_err(|_| ERROR)?;
            let result = self
                .decoder
                .run(ort::inputs!["codes" => input])
                .map_err(|_| ERROR)?;
            let audio = floats(result.get("audio").ok_or(ERROR)?)?;
            let skip = (keep - from) * FRAME;
            let take = audio.len().saturating_sub(skip).min((end - keep) * FRAME);
            let dest = (keep - before) * FRAME;
            if take > 0 {
                samples[dest..dest + take].copy_from_slice(&audio[skip..skip + take]);
            }
        }
        Ok(samples)
    }
}

fn row(data: &[f32], i: usize) -> &[f32] {
    &data[i * H..(i + 1) * H]
}
fn row_mut(data: &mut [f32], i: usize) -> Option<&mut [f32]> {
    data.get_mut(i * H..(i + 1) * H)
}
fn add(out: &mut Vec<f32>, a: &[f32], b: &[f32]) {
    out.extend(a.iter().zip(b).map(|(a, b)| a + b));
}

fn floats(value: &DynValue) -> Result<&[f32], String> {
    value
        .try_extract_tensor::<f32>()
        .map(|(_, samples)| samples)
        .map_err(|_| ERROR.into())
}

fn first_floats(
    graph: &mut Session,
    inputs: Vec<(&str, SessionInputValue<'_>)>,
) -> Result<Vec<f32>, String> {
    let rows = graph.run(inputs).map_err(|_| ERROR)?;
    Ok(floats(&rows[0])?.to_vec())
}

fn embed(graph: &mut Session, ids: &[i64]) -> Result<Vec<f32>, String> {
    let tensor = Tensor::from_array(([1, ids.len()], ids.to_vec())).map_err(|_| ERROR)?;
    let name = graph.inputs()[0].name().to_owned();
    first_floats(graph, vec![(&name, (&tensor).into())])
}

fn talk(
    cache: &mut Cache,
    embed: Vec<f32>,
    n: usize,
    len: usize,
    positions: Vec<i64>,
    prior: &[DynValue],
) -> Result<Vec<DynValue>, String> {
    let emb = Tensor::from_array(([1, n, H], embed)).map_err(|_| ERROR)?;
    let mask = Tensor::from_array(([1, len], vec![1_i64; len])).map_err(|_| ERROR)?;
    let pos = Tensor::from_array(([3, 1, n], positions)).map_err(|_| ERROR)?;
    cache.run(
        vec![
            ("inputs_embeds", (&emb).into()),
            ("attention_mask", (&mask).into()),
            ("position_ids", (&pos).into()),
        ],
        prior,
    )
}

fn first_code(
    logits: &DynValue,
    history: &[usize],
    eos: usize,
    seed: &mut u64,
) -> Result<usize, String> {
    let logits = floats(logits)?;
    let slice = logits
        .get(logits.len().saturating_sub(VOCAB)..)
        .filter(|r| r.len() == VOCAB)
        .ok_or(ERROR)?;
    let mut values = slice
        .iter()
        .enumerate()
        .map(|(i, v)| {
            if i >= H && i != eos {
                f64::NEG_INFINITY
            } else {
                f64::from(*v)
            }
        })
        .collect::<Vec<_>>();
    let mut seen = [false; VOCAB];
    for &i in history.iter().rev().take(64) {
        if !seen[i] {
            seen[i] = true;
            let v = &mut values[i];
            *v = if *v < 0.0 { *v * 1.05 } else { *v / 1.05 };
        }
    }
    draw(values, seed)
}

fn draw(mut values: Vec<f64>, seed: &mut u64) -> Result<usize, String> {
    if !(50..=VOCAB).contains(&values.len()) {
        return Err(ERROR.into());
    }
    let mut sorted = values.clone();
    sorted.sort_unstable_by(f64::total_cmp);
    let threshold = sorted[sorted.len() - 50];
    let top = sorted[sorted.len() - 1];
    let mut total = 0.0;
    for v in &mut values {
        *v = if *v < threshold {
            0.0
        } else {
            ((*v - top) / 0.9).exp()
        };
        total += *v;
    }
    let target = total * uniform(seed);
    let mut sum = 0.0;
    let mut kept = None;
    for (i, w) in values.into_iter().enumerate() {
        sum += w;
        if w > 0.0 {
            if sum >= target {
                return Ok(i);
            }
            kept = Some(i);
        }
    }
    kept.ok_or_else(|| ERROR.into())
}

fn predict(
    graph: &mut Session,
    hidden: &[f32],
    code: usize,
    seed: &mut u64,
) -> Result<Codes, String> {
    let hidden = Tensor::from_array(([1, H], hidden.to_vec())).map_err(|_| ERROR)?;
    let first = Tensor::from_array(([1], vec![code as i64])).map_err(|_| ERROR)?;
    let noise = (0..(W - 1) * H)
        .map(|_| -(-uniform(seed).clamp(1.0e-10, 1.0 - 1.0e-7).ln()).ln() as f32)
        .collect::<Vec<_>>();
    let noise = Tensor::from_array(([W - 1, H], noise)).map_err(|_| ERROR)?;
    let temp = Tensor::from_array(([1], vec![0.9_f32])).map_err(|_| ERROR)?;
    let top_k = Tensor::from_array(([1], vec![50_i64])).map_err(|_| ERROR)?;
    let top_p = Tensor::from_array(([1], vec![1.0_f32])).map_err(|_| ERROR)?;
    let result = graph.run(ort::inputs!["talker_hidden" => hidden, "code0" => first, "noise" => noise, "temperature" => temp, "top_k" => top_k, "top_p" => top_p]).map_err(|e| format!("{ERROR}: {e}"))?;
    let (_, values) = result
        .get("codes")
        .ok_or(ERROR)?
        .try_extract_tensor::<i64>()
        .map_err(|_| ERROR)?;
    values.try_into().map_err(|_| ERROR.into())
}

impl Base {
    fn predict(
        &mut self,
        codec: &mut Session,
        hidden: &[f32],
        code: usize,
        seed: &mut u64,
    ) -> Result<Codes, String> {
        let mut codes = [0; W];
        codes[0] = code as i64;
        let mut inputs = hidden.to_vec();
        inputs.extend(embed(codec, &codes[..1])?);
        let mut prior = Vec::new();
        for (i, code) in codes.iter_mut().enumerate().skip(1) {
            let head = Tensor::from_array(([1], vec![i as i64 - 1])).map_err(|_| ERROR)?;
            let width = if i == 1 { 2 } else { 1 };
            let emb = Tensor::from_array(([1, width, H], inputs)).map_err(|_| ERROR)?;
            prior = self.step.run(
                vec![("head", (&head).into()), ("inputs_embeds", (&emb).into())],
                &prior,
            )?;
            *code = draw(
                floats(&prior[0])?.iter().map(|v| f64::from(*v)).collect(),
                seed,
            )? as i64;
            inputs = if i + 1 < W {
                let v = Tensor::from_array(([1], vec![*code])).map_err(|_| ERROR)?;
                first_floats(
                    &mut self.group,
                    vec![("codes", (&v).into()), ("group", (&head).into())],
                )?
            } else {
                Vec::new()
            };
        }
        Ok(codes)
    }
}
