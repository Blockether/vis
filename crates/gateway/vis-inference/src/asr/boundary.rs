//! Repair a cut inside speech without adding a segment to the transcript clock.
use super::{Final, MS};

pub(super) fn repair(
    pcm: &[f32],
    cut: usize,
    left: &mut String,
    right: &mut String,
    context: Final<'_>,
    transcribe: &mut impl FnMut(&[f32]) -> Result<String, vis_inference_c::Error>,
) {
    if left.split_whitespace().count() < 2 || right.split_whitespace().count() < 2 {
        return;
    }
    let start = cut.saturating_sub(3000 * MS);
    let end = cut.saturating_add(3000 * MS).min(pcm.len());
    if let Some(audio) = pcm.get(start..end)
        && (context.speech)(audio).active_at(cut.saturating_sub(start))
        && let Ok(bridge) = transcribe(audio)
        && let Some((a, b)) = merge(left, right, &bridge)
    {
        *left = a;
        *right = b;
    }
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

fn merge(left: &str, right: &str, bridge: &str) -> Option<(String, String)> {
    let a: Vec<_> = left.split_whitespace().collect();
    let b: Vec<_> = right.split_whitespace().collect();
    let m: Vec<_> = bridge.split_whitespace().collect();
    let keys = |v: &[&str]| v.iter().map(|w| key(w)).collect::<Vec<_>>();
    let (ak, bk, mk) = (keys(&a), keys(&b), keys(&m));
    let near: Vec<_> = ak
        .iter()
        .skip(ak.len().saturating_sub(11))
        .chain(bk.iter().take(11))
        .cloned()
        .collect();
    if repeats(&near) {
        return None;
    }
    let ends = anchors(&bk, &mk, false);
    let mut result = None;
    for (drop_left, pos) in anchors(&ak, &mk, true) {
        let start = pos.saturating_add(2);
        for &(drop_right, end) in &ends {
            if end < start || end.saturating_sub(start) > 4 {
                continue;
            }
            let keep = a.len().checked_sub(drop_left)?;
            let insert = m.get(start..end)?;
            let mut first = a.get(..keep)?.to_vec();
            first.extend_from_slice(insert);
            let last = b.get(drop_right..)?;
            let joined = first.iter().chain(last).map(|w| key(w)).collect::<Vec<_>>();
            if let Some((prior, _, _)) = &result {
                if prior != &joined {
                    return None;
                }
            } else {
                result = Some((joined, first.join(" "), last.join(" ")));
            }
        }
    }
    let (joined, first, last) = result?;
    if joined.iter().eq(ak.iter().chain(&bk)) {
        return None;
    }
    Some((first, last))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ambiguous_empty_and_repeated_readings_keep_the_original() {
        for bridge in ["", "a b x c d a b y c d", "a b c"] {
            assert_eq!(merge("a b", "c d", bridge), None);
        }
        assert_eq!(merge("a b to to", "to to c d", "a b to c d"), None);
        assert_eq!(
            merge("a b tak jest", "tak jest c d", "a b tak jest c d"),
            None
        );
    }
}
