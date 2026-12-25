//! All ranges use the original recording's 16 kHz sample clock.
use super::{WINDOW_S, window_samples};
use std::{
    ops::Range,
    sync::atomic::{AtomicBool, Ordering},
};

#[derive(Debug)]
pub struct Recording<'a> {
    source: Source<'a>,
    cancelled: Option<&'a AtomicBool>,
}

#[derive(Debug)]
enum Source<'a> {
    Pcm(&'a [f32]),
    Wav(vis_inference_c::Wav),
}

impl<'a> Recording<'a> {
    pub fn pcm(samples: &'a [f32]) -> Self {
        Self {
            source: Source::Pcm(samples),
            cancelled: None,
        }
    }

    pub fn wav(file: vis_inference_c::Wav) -> Self {
        Self {
            source: Source::Wav(file),
            cancelled: None,
        }
    }

    pub fn cancellable(mut self, flag: &'a AtomicBool) -> Self {
        self.cancelled = Some(flag);
        self
    }

    pub(crate) fn is_file(&self) -> bool {
        matches!(self.source, Source::Wav(_))
    }

    pub(crate) fn len(&self) -> usize {
        match &self.source {
            Source::Pcm(samples) => samples.len(),
            Source::Wav(file) => file.sample_count(),
        }
    }

    pub(crate) fn read(&mut self, range: Range<usize>) -> Result<&[f32], String> {
        if self
            .cancelled
            .is_some_and(|flag| flag.load(Ordering::Relaxed))
        {
            return Err("Transcription cancelled".into());
        }
        match &mut self.source {
            Source::Pcm(samples) => samples
                .get(range)
                .ok_or_else(|| "Invalid speech window".into()),
            Source::Wav(file) => file.read(range).map_err(|e| e.to_string()),
        }
    }

    /// Keep a full window of lookahead so a read boundary never becomes a speech cut.
    pub(super) fn split(&mut self, window: Range<usize>) -> Result<Vec<Range<usize>>, String> {
        let mut start = window.start;
        let mut spans = Vec::new();
        let size = window_samples();
        while start < window.end {
            let end = start.saturating_add(size.saturating_mul(3)).min(window.end);
            let block = self.read(start..end)?;
            let parts =
                vis_inference_c::split(block, f32::from(WINDOW_S)).map_err(|e| e.to_string())?;
            let base = start;
            for part in parts {
                if end < window.end && part.start >= size {
                    break;
                }
                start = base.saturating_add(part.end);
                spans.push(base.saturating_add(part.start)..start);
            }
            if start == base {
                return Err("Cannot split speech window".into());
            }
        }
        Ok(spans)
    }
}

#[test]
fn read_boundaries_do_not_move_pause_or_energy_cuts() {
    let rate = super::RATE as usize;
    let mut pcm = vec![0.2; 103 * rate];
    for second in [19, 38, 60, 94] {
        pcm[second * rate..(second + 1) * rate].fill(0.);
    }
    let offset = 1234;
    let expected = vis_inference_c::split(&pcm[offset..], f32::from(WINDOW_S))
        .unwrap()
        .into_iter()
        .map(|r| r.start + offset..r.end + offset)
        .collect::<Vec<_>>();
    assert_eq!(
        Recording::pcm(&pcm).split(offset..pcm.len()).unwrap(),
        expected
    );
}
