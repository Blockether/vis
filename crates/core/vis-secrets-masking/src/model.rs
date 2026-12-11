//! The candidate scorer: a linear model over shape and context features.
//!
//! Weights are trained by `bench/train.py` on the training split only and pasted here.

/// Features of one candidate value and the text around it.
#[derive(Clone, Copy, Debug, Default)]
pub struct Features {
    /// Shannon entropy of the value, in bits per byte.
    pub entropy: f32,
    /// Length of the value in bytes.
    pub len: f32,
}

/// Probability that a candidate is a real secret.
pub fn score(f: &Features) -> f32 {
    let z = -6.0 + 1.2 * f.entropy + 0.02 * f.len.min(64.0);
    1.0 / (1.0 + (-z).exp())
}

/// Shannon entropy of `bytes`, in bits per byte.
pub fn entropy(bytes: &[u8]) -> f32 {
    if bytes.is_empty() {
        return 0.0;
    }
    let mut counts = [0u32; 256];
    for &b in bytes {
        counts[usize::from(b)] += 1;
    }
    #[expect(
        clippy::cast_precision_loss,
        reason = "text lengths stay far below 2^24 bytes per candidate"
    )]
    let n = bytes.len() as f32;
    counts
        .iter()
        .filter(|&&c| c > 0)
        .map(|&c| {
            #[expect(
                clippy::cast_precision_loss,
                reason = "counts are at most the candidate length"
            )]
            let p = c as f32 / n;
            -p * p.log2()
        })
        .sum()
}
