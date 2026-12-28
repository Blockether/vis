//! Sample rate conversion in the C engine.

unsafe extern "C" {
    safe fn tstt_resample_room(first: usize, ratio: f64, limit: f64) -> usize;
    safe fn tstt_resample_table(width: f64, cap: usize) -> usize;
    fn tstt_resample(
        input: *const f32,
        n: usize,
        base: usize,
        first: usize,
        ratio: f64,
        cutoff: f64,
        width: f64,
        limit: f64,
        table: *mut f64,
        out: *mut f32,
        cap: usize,
    ) -> usize;
}

/// A windowed-sinc filter from one sample rate to another.
#[derive(Debug, Clone, Copy)]
pub struct Sinc {
    ratio: f64,
    cutoff: f64,
    width: f64,
}

impl Sinc {
    pub fn new(from: u32, to: u32) -> Self {
        let ratio = f64::from(to.max(1)) / f64::from(from.max(1));
        let cutoff = ratio.min(1.0);
        Self {
            ratio,
            cutoff,
            width: 16.0 / cutoff,
        }
    }

    /// Output samples for one input sample.
    pub fn ratio(&self) -> f64 {
        self.ratio
    }

    /// Input samples on each side that one output sample reads.
    pub fn width(&self) -> f64 {
        self.width
    }

    /// The output samples from index `first` whose position in the input is before `limit`. `input` starts at the
    /// absolute input index `base`; samples outside of it count as silence.
    pub fn run(&self, input: &[f32], base: usize, first: usize, limit: f64) -> Vec<f32> {
        let cap = tstt_resample_room(first, self.ratio, limit);
        if cap == 0 {
            return Vec::new();
        }
        let mut table = vec![0.0; tstt_resample_table(self.width, cap)];
        let mut out = vec![0.0; cap];
        // SAFETY: the engine reads `input`, fills at most `cap` values of `out` and stays inside `table`, whose size
        // it gave for this width and `cap`.
        let n = unsafe {
            tstt_resample(
                input.as_ptr(),
                input.len(),
                base,
                first,
                self.ratio,
                self.cutoff,
                self.width,
                limit,
                table.as_mut_ptr(),
                out.as_mut_ptr(),
                cap,
            )
        };
        out.truncate(n);
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The formula of one output sample, as the kernel must compute it to the last bit.
    fn plain(sinc: Sinc, input: &[f32], index: usize) -> f32 {
        let t = index as f64 / sinc.ratio;
        let lo = (t - sinc.width).ceil().max(0.0) as usize;
        let hi = ((t + sinc.width) as usize + 1).min(input.len());
        (lo..hi)
            .map(|j| {
                let d = j as f64 - t;
                let x = std::f64::consts::PI * sinc.cutoff * d;
                let value = if x == 0.0 { 1.0 } else { x.sin() / x };
                let window = 0.5 + 0.5 * (std::f64::consts::PI * d / sinc.width).cos();
                f64::from(input[j]) * sinc.cutoff * value * window
            })
            .sum::<f64>() as f32
    }

    #[test]
    fn kernel_has_the_bits_of_the_formula() {
        let input: Vec<f32> = (0..30_000_u32)
            .map(|n| (n.wrapping_mul(2_654_435_761) as i32 as f32) * 2.0_f32.powi(-31))
            .collect();
        for (from, to) in [
            (24_000, 16_000),
            (16_000, 24_000),
            (48_000, 16_000),
            (44_100, 16_000),
            (8_000, 16_000),
            (192_000, 16_000),
            (12_345, 16_000),
        ] {
            let sinc = Sinc::new(from, to);
            for input in [
                &input[..0],
                &input[..1],
                &input[..7],
                &input[..],
                &[0.0; 500],
                &[-0.0; 500],
            ] {
                let limit = input.len() as f64;
                let out = sinc.run(input, 0, 0, limit);
                assert_eq!(out.len(), (limit * sinc.ratio).ceil() as usize);
                for (index, value) in out.iter().enumerate() {
                    assert_eq!(
                        value.to_bits(),
                        plain(sinc, input, index).to_bits(),
                        "{from} {to} {index}"
                    );
                }
                // A later start over the input that is still needed gives the same samples.
                let first = out.len() / 2;
                let base = (first as f64 / sinc.ratio - sinc.width).max(0.0) as usize;
                let rest = sinc.run(
                    &input[base.min(input.len())..],
                    base.min(input.len()),
                    first,
                    limit,
                );
                assert_eq!(rest, out[first..], "{from} {to}");
            }
        }
    }
}
