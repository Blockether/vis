//! Repair a cut inside speech without adding a segment to the transcript clock.
use super::{DecodeResult, Final, TimedWord, timing};
use std::ops::Range;

/// The words around a cut inside speech, on the clock of the recording. `audio` begins at `start`.
pub(super) fn bridge(
    audio: &[f32],
    start: usize,
    cut: usize,
    context: Final<'_>,
    transcribe: &mut impl FnMut(&[f32]) -> DecodeResult,
) -> Vec<TimedWord> {
    if !(context.speech)(audio).active_at(cut.saturating_sub(start)) {
        return Vec::new();
    }
    let mut words = transcribe(audio).map_or_else(|_| Vec::new(), |reading| reading.words);
    timing::offset(&mut words, start);
    words
}

/// Puts what `bridge` heard at the cut between `left` and `right`.
pub(super) fn repair(
    mut bridge: Vec<TimedWord>,
    left: &mut Vec<TimedWord>,
    right: &mut Vec<TimedWord>,
) {
    let keys = |words: &[TimedWord]| words.iter().map(|w| key(&w.text)).collect::<Vec<_>>();
    let Some(edit) = merge(&keys(left), &keys(right), &keys(&bridge)) else {
        return;
    };
    // Keep both matching anchors on their original clocks. Only the gap comes from the bridge.
    let before = left.get(..edit.keep).and_then(<[_]>::last);
    let (Some(before), Some(after)) = (before, right.get(edit.drop_right)) else {
        return;
    };
    let (lower, upper) = (before.end_seconds, after.start_seconds);
    if lower > upper {
        return;
    }
    left.truncate(edit.keep);
    right.drain(..edit.drop_right);
    for mut word in bridge.drain(edit.insert) {
        word.start_seconds = word.start_seconds.clamp(lower, upper);
        word.end_seconds = word.end_seconds.clamp(lower, upper);
        left.push(word);
    }
}

struct Edit {
    keep: usize,
    insert: Range<usize>,
    drop_right: usize,
}

fn key(word: &str) -> String {
    word.trim_matches(|c: char| !c.is_alphanumeric())
        .to_lowercase()
}

// Match ordered pairs near the cut. Repeated words cannot identify a position.
fn anchors<'a>(side: &'a [String], bridge: &'a [String], left: bool) -> Vec<(usize, usize)> {
    let mut hits = Vec::new();
    for (i, pair) in side.array_windows::<2>().enumerate() {
        let skip = if left {
            side.len().saturating_sub(i.saturating_add(2))
        } else {
            i
        };
        let [a, b] = pair;
        if skip > 3 || a.is_empty() || b.is_empty() || a == b {
            continue;
        }
        for (j, other) in bridge.array_windows::<2>().enumerate() {
            if pair == other {
                hits.push((skip, j));
            }
        }
    }
    hits
}

fn repeats(words: &[String]) -> bool {
    [1, 2, 3, 4].into_iter().any(|n: usize| {
        words.windows(n.saturating_mul(2)).any(|w| {
            let (a, b) = w.split_at(n);
            a == b
        })
    })
}

fn merge(ak: &[String], bk: &[String], mk: &[String]) -> Option<Edit> {
    let near: Vec<_> = ak
        .iter()
        .skip(ak.len().saturating_sub(11))
        .chain(bk.iter().take(11))
        .cloned()
        .collect();
    if repeats(&near) {
        return None;
    }
    let ends = anchors(bk, mk, false);
    let mut result = None;
    for (drop_left, pos) in anchors(ak, mk, true) {
        let start = pos.saturating_add(2);
        for &(drop_right, end) in &ends {
            if end < start || end.saturating_sub(start) > 4 {
                continue;
            }
            let keep = ak.len().checked_sub(drop_left)?;
            let joined = ak
                .iter()
                .take(keep)
                .chain(mk.iter().take(end).skip(start))
                .chain(bk.iter().skip(drop_right))
                .collect::<Vec<_>>();
            if let Some((prior, _)) = &result {
                if prior != &joined {
                    return None;
                }
            } else {
                result = Some((
                    joined,
                    Edit {
                        keep,
                        insert: start..end,
                        drop_right,
                    },
                ));
            }
        }
    }
    let (joined, edit) = result?;
    if joined.into_iter().eq(ak.iter().chain(bk)) {
        return None;
    }
    Some(edit)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ambiguous_empty_and_repeated_readings_keep_the_original() {
        let keys = |s: &str| s.split_whitespace().map(key).collect::<Vec<_>>();
        let merge = |a, b, m| super::merge(&keys(a), &keys(b), &keys(m));
        for bridge in ["", "a b x c d a b y c d", "a b c"] {
            assert!(merge("a b", "c d", bridge).is_none());
        }
        assert!(merge("a b to to", "to to c d", "a b to c d").is_none());
        assert!(merge("a b tak jest", "tak jest c d", "a b tak jest c d").is_none());
    }
}
