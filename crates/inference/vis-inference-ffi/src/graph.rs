//! ORT session and random helpers shared by the TTS graphs.

use ort::session::Session;
use std::path::Path;

pub(crate) fn cache_names(prefix: &str, layers: usize) -> Vec<String> {
    (0..layers)
        .flat_map(|i| [format!("{prefix}_key_{i}"), format!("{prefix}_value_{i}")])
        .collect()
}

pub(crate) fn session(dir: &Path, file: &str) -> ort::Result<Session> {
    let loaded = Session::builder()?
        .with_intra_threads(4)?
        .with_inter_op_spinning(false)?
        .with_intra_op_spinning(false)?
        .commit_from_file(dir.join(file));
    if let Err(error) = &loaded {
        eprintln!("ONNX Runtime cannot load {file}: {error}");
    }
    loaded
}

pub(crate) fn uniform(seed: &mut u64) -> f64 {
    *seed = seed.wrapping_add(0x9E3779B97F4A7C15);
    let mut z = *seed;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D049BB133111EB);
    ((z ^ (z >> 31)) >> 11) as f64 * (1.0 / (1u64 << 53) as f64)
}

pub(crate) fn gaussian(seed: &mut u64) -> (f32, f32) {
    let r = (-2.0 * (1.0 - uniform(seed)).ln()).sqrt();
    let t = std::f64::consts::TAU * uniform(seed);
    ((r * t.cos()) as f32, (r * t.sin()) as f32)
}
