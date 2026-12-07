//! Helpers shared by the input and output stream adapters.

macro_rules! match_pcm {
    ($format:expr, $f:ident($($arg:expr),* $(,)?)) => {
        match $format {
            cpal::SampleFormat::I8 => $f::<i8>($($arg),*),
            cpal::SampleFormat::I16 => $f::<i16>($($arg),*),
            cpal::SampleFormat::I24 => $f::<cpal::I24>($($arg),*),
            cpal::SampleFormat::I32 => $f::<i32>($($arg),*),
            cpal::SampleFormat::I64 => $f::<i64>($($arg),*),
            cpal::SampleFormat::U8 => $f::<u8>($($arg),*),
            cpal::SampleFormat::U16 => $f::<u16>($($arg),*),
            cpal::SampleFormat::U24 => $f::<cpal::U24>($($arg),*),
            cpal::SampleFormat::U32 => $f::<u32>($($arg),*),
            cpal::SampleFormat::U64 => $f::<u64>($($arg),*),
            cpal::SampleFormat::F32 => $f::<f32>($($arg),*),
            cpal::SampleFormat::F64 => $f::<f64>($($arg),*),
            other => Err(anyhow::anyhow!("Unsupported audio sample format: {other}")),
        }
    };
}

/// Keep the fractional frame position from one audio packet to the next.
pub(super) struct Resampler {
    input: u64,
    output: u64,
    phase: u64,
}

impl Resampler {
    pub(super) fn new(input: u32, output: u32) -> Self {
        Self {
            input: u64::from(input),
            output: u64::from(output),
            phase: 0,
        }
    }

    pub(super) fn copies(&mut self) -> u64 {
        self.phase += self.output;
        let copies = self.phase / self.input;
        self.phase %= self.input;
        copies
    }
}
