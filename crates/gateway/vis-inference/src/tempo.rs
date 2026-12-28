//! Change the tempo of speech and keep its pitch.

/// 60 ms, 10 ms and 15 ms at 24 kHz.
const SEGMENT: usize = 1440;
const OVERLAP: usize = 240;
const SEARCH: usize = 360;
/// 10 ms.
const HOP: usize = 240;
/// The noise of a pause. Speech is louder than -40 dB.
const QUIET: f32 = 0.01;
/// 400 ms.
const PAUSE_HOPS: usize = 40;

/// Join pieces of `pcm` that overlap where their waves match best (WSOLA).
pub(crate) fn faster(pcm: Vec<f32>, tempo: f64) -> Vec<f32> {
    if pcm.len() < 2 * (SEGMENT + SEARCH) {
        return pcm;
    }
    let step = ((SEGMENT - OVERLAP) as f64 * tempo).round() as usize;
    let body = SEGMENT - OVERLAP;
    let mut out = Vec::with_capacity(pcm.len());
    out.extend_from_slice(&pcm[..body]);
    let mut tail = &pcm[body..SEGMENT];
    let mut at = step;
    while at + SEARCH + SEGMENT <= pcm.len() {
        let start = at + best_offset(tail, &pcm[at..at + SEARCH + OVERLAP]);
        cross_fade(&mut out, tail, &pcm[start..start + OVERLAP]);
        out.extend_from_slice(&pcm[start + OVERLAP..start + body]);
        tail = &pcm[start + body..start + SEGMENT];
        at += step;
    }
    let rest = &pcm[at.min(pcm.len() - OVERLAP)..];
    let search = rest.len().min(SEARCH + OVERLAP);
    let rest = &rest[best_offset(tail, &rest[..search])..];
    cross_fade(&mut out, tail, &rest[..OVERLAP]);
    out.extend_from_slice(&rest[OVERLAP..]);
    out
}

/// Cut the middle of each pause that is longer than a person makes. No word is lost.
pub(crate) fn shorter_pauses(pcm: &[f32]) -> Vec<f32> {
    let mut out = Vec::with_capacity(pcm.len());
    let mut quiet = 0;
    for hop in pcm.chunks(HOP) {
        let power = hop.iter().map(|n| n * n).sum::<f32>() / hop.len() as f32;
        quiet = if power.sqrt() < QUIET { quiet + 1 } else { 0 };
        // The pause keeps its start. Its last piece joins the next word.
        if quiet > PAUSE_HOPS {
            let at = out.len() - HOP;
            let last = out.split_off(at);
            if hop.len() == HOP {
                cross_fade(&mut out, &last, hop);
            } else {
                out.extend(last);
            }
        } else {
            out.extend_from_slice(hop);
        }
    }
    out
}

/// Where in `area` the wave is most like `tail`.
fn best_offset(tail: &[f32], area: &[f32]) -> usize {
    let mut best = (0, f32::MIN);
    for (offset, piece) in area.windows(tail.len()).enumerate() {
        let (dot, energy) = tail
            .iter()
            .zip(piece)
            .fold((0.0, 1.0e-6_f32), |(dot, energy), (a, b)| {
                (dot + a * b, energy + b * b)
            });
        let score = dot / energy.sqrt();
        if score > best.1 {
            best = (offset, score);
        }
    }
    best.0
}

fn cross_fade(out: &mut Vec<f32>, from: &[f32], to: &[f32]) {
    let len = from.len() as f32;
    out.extend(from.iter().zip(to).enumerate().map(|(at, (a, b))| {
        let mix = at as f32 / len;
        a * (1.0 - mix) + b * mix
    }));
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn speech_gets_shorter_and_keeps_its_pitch() {
        let tone = |hz: f32, len: usize| -> Vec<f32> {
            (0..len)
                .map(|at| (at as f32 * hz * std::f32::consts::TAU / 24_000.0).sin())
                .collect()
        };
        let crossings = |pcm: &[f32]| {
            pcm.windows(2)
                .filter(|pair| pair[0] < 0.0 && pair[1] >= 0.0)
                .count() as f64
                / pcm.len() as f64
        };
        for hz in [110.0, 220.0, 317.0] {
            let pcm = tone(hz, 48_000);
            let fast = faster(pcm.clone(), 1.1);
            let ratio = pcm.len() as f64 / fast.len() as f64;
            assert!((1.07..1.13).contains(&ratio), "{hz} Hz: {ratio}");
            let pitch = crossings(&fast) / crossings(&pcm);
            assert!((0.98..1.02).contains(&pitch), "{hz} Hz: {pitch}");
            // A bad join makes a click: a jump that the tone does not have.
            let jump = |pcm: &[f32]| {
                pcm.windows(2)
                    .map(|pair| (pair[1] - pair[0]).abs())
                    .fold(0.0, f32::max)
            };
            assert!(jump(&fast) < jump(&pcm) * 1.5, "{hz} Hz");
        }
    }

    #[test]
    fn a_long_pause_gets_short_and_keeps_the_words() {
        let mut pcm = vec![0.3; 4_800];
        pcm.extend(vec![0.001; 48_000]);
        pcm.extend(vec![0.4; 4_850]);
        let short = shorter_pauses(&pcm);
        assert_eq!(short.len(), 4_800 + 40 * HOP + 4_850);
        assert_eq!(short.iter().filter(|n| **n == 0.3).count(), 4_800);
        assert_eq!(short.iter().filter(|n| **n == 0.4).count(), 4_850);
        pcm.truncate(4_800 + 9_000);
        assert_eq!(shorter_pauses(&pcm), pcm);
    }

    #[test]
    fn every_length_is_safe() {
        for len in (0..9_000).step_by(37) {
            assert!(faster(vec![0.1; len], 1.1).len() <= len.max(1));
        }
    }
}
