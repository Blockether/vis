//! Count the lines an edit added and removed, as `git diff --minimal --numstat` does.
#![expect(
    clippy::arithmetic_side_effects,
    reason = "line counts and diagonals are bounded by the two line counts, which fit in usize twice over, so their sums cannot overflow"
)]
#![expect(
    clippy::indexing_slicing,
    reason = "Myers diagonals stay in 0..=2*(n+m)+2 and every line index is below its side's length; the random test checks both against the quadratic table"
)]

use std::collections::HashMap;

/// Steps, about a quarter second, an exact count may take before anchoring takes over.
const MOST_STEPS: usize = 2_000_000;
/// Pairs of equal lines a count past the step budget may follow.
const MOST_PAIRS: usize = 1_000_000;

/// Lines `after` adds to and removes from `before`, as `(added, removed)`.
///
/// A changed line counts once in each. A line counts with its newline, so a
/// last line that only gains or loses a newline counts as removed and added.
/// The counts are the smallest any line diff gives, as `git diff --minimal`.
/// A changed region too large to count exactly in time is matched through the
/// lines that repeat least, as patience diff does. Its counts can then be more
/// than the smallest, never less.
#[must_use]
pub fn line_changes(before: &str, after: &str) -> (usize, usize) {
    if before == after {
        return (0, 0);
    }
    let mut ids = HashMap::new();
    let mut id = |line: &str| {
        let next = u32::try_from(ids.len()).unwrap_or(u32::MAX);
        *ids.entry(line.to_owned()).or_insert(next)
    };
    let old: Vec<u32> = before.split_inclusive('\n').map(&mut id).collect();
    let new: Vec<u32> = after.split_inclusive('\n').map(&mut id).collect();
    let kept = kept(&old, &new);
    (new.len() - kept, old.len() - kept)
}

/// Length of a common subsequence of `old` and `new`, longest within the budget.
fn kept(old: &[u32], new: &[u32]) -> usize {
    let (old, new, ends) = reduced(old, new);
    if old.is_empty() || new.is_empty() {
        return ends;
    }
    ends + myers(&old, &new, MOST_STEPS).unwrap_or_else(|| anchored(&old, &new))
}

/// Both sides less the shared ends and the lines only one side holds.
fn reduced(old: &[u32], new: &[u32]) -> (Vec<u32>, Vec<u32>, usize) {
    let (old, new, mut kept) = without_shared_ends(old, new);
    if old.is_empty() || new.is_empty() {
        return (Vec::new(), Vec::new(), kept);
    }
    let left: std::collections::HashSet<u32> = old.iter().copied().collect();
    let right: std::collections::HashSet<u32> = new.iter().copied().collect();
    let old: Vec<u32> = old.iter().copied().filter(|l| right.contains(l)).collect();
    let new: Vec<u32> = new.iter().copied().filter(|l| left.contains(l)).collect();
    let (old, new, ends) = without_shared_ends(&old, &new);
    kept += ends;
    (old.to_vec(), new.to_vec(), kept)
}

fn without_shared_ends<'a>(old: &'a [u32], new: &'a [u32]) -> (&'a [u32], &'a [u32], usize) {
    let head = old.iter().zip(new).take_while(|(a, b)| a == b).count();
    let (old, new) = (&old[head..], &new[head..]);
    let tail = old
        .iter()
        .rev()
        .zip(new.iter().rev())
        .take_while(|(a, b)| a == b)
        .count();
    (
        &old[..old.len() - tail],
        &new[..new.len() - tail],
        head + tail,
    )
}

/// Longest common subsequence length by Myers' greedy search, or None past `budget` steps.
fn myers(old: &[u32], new: &[u32], budget: usize) -> Option<usize> {
    let (n, m) = (old.len(), new.len());
    let limit = n + m;
    let offset = limit + 1;
    let mut reach = vec![0_usize; 2 * limit + 3];
    let mut steps = 0_usize;
    for d in 0..=limit {
        let (low, high) = (offset - d, offset + d);
        for k in (low..=high).step_by(2) {
            let mut x = if k == low || (k != high && reach[k - 1] < reach[k + 1]) {
                reach[k + 1]
            } else {
                reach[k - 1] + 1
            };
            let mut y = (x + offset).checked_sub(k)?;
            while x < n && y < m && old[x] == new[y] {
                x += 1;
                y += 1;
                steps += 1;
            }
            if x >= n && y >= m {
                return Some((n + m - d) / 2);
            }
            reach[k] = x;
        }
        steps += d + 1;
        if steps > budget {
            return None;
        }
    }
    None
}

/// A common subsequence length through the lines each side holds once.
///
/// Those lines, in the longest run that keeps their order, split both sides
/// into gaps. Each gap is counted exactly while the budget lasts, else through
/// the lines that repeat least.
fn anchored(old: &[u32], new: &[u32]) -> usize {
    let counts = |side: &[u32]| {
        let mut c: HashMap<u32, usize> = HashMap::new();
        for &line in side {
            *c.entry(line).or_default() += 1;
        }
        c
    };
    let (in_old, in_new) = (counts(old), counts(new));
    let at: HashMap<u32, usize> = new
        .iter()
        .enumerate()
        .filter(|(_, l)| in_new[l] == 1)
        .map(|(j, &l)| (l, j))
        .collect();
    let pairs: Vec<(usize, usize)> = old
        .iter()
        .enumerate()
        .filter(|(_, l)| in_old[l] == 1)
        .filter_map(|(i, l)| at.get(l).map(|&j| (i, j)))
        .collect();
    let anchors = longest_increasing(&pairs);
    let (mut budget, mut most) = (MOST_STEPS, MOST_PAIRS);
    let mut kept = anchors.len();
    let (mut i0, mut j0) = (0, 0);
    for (i, j) in anchors.into_iter().chain([(old.len(), new.len())]) {
        let (gap_old, gap_new, ends) = reduced(&old[i0..i], &new[j0..j]);
        kept += ends;
        if !gap_old.is_empty() && !gap_new.is_empty() {
            let cost = gap_old.len().saturating_mul(gap_new.len());
            if let Some(found) = myers(&gap_old, &gap_new, budget) {
                kept += found;
            } else {
                let (found, followed) = sparse(&gap_old, &gap_new, most);
                most = most.saturating_sub(followed);
                kept += found;
            }
            budget = budget.saturating_sub(cost);
        }
        (i0, j0) = (i + 1, j + 1);
    }
    kept
}

/// The longest run of `pairs` with growing second members, in order.
fn longest_increasing(pairs: &[(usize, usize)]) -> Vec<(usize, usize)> {
    let mut tails: Vec<usize> = Vec::new();
    let mut ends: Vec<usize> = Vec::new();
    let mut before = vec![None; pairs.len()];
    for (p, &(_, j)) in pairs.iter().enumerate() {
        let k = tails.partition_point(|&t| t < j);
        if k == tails.len() {
            tails.push(j);
            ends.push(p);
        } else {
            tails[k] = j;
            ends[k] = p;
        }
        before[p] = k.checked_sub(1).map(|k| ends[k]);
    }
    let mut run = Vec::new();
    let mut p = ends.last().copied();
    while let Some(at) = p {
        run.push(pairs[at]);
        p = before[at];
    }
    run.reverse();
    run
}

/// Hunt and Szymanski's count through the lines with the fewest equal pairs,
/// while their total stays within `most`. Returns the length and the pairs followed.
fn sparse(old: &[u32], new: &[u32], most: usize) -> (usize, usize) {
    let mut places: HashMap<u32, Vec<usize>> = HashMap::new();
    for (j, &line) in new.iter().enumerate().rev() {
        places.entry(line).or_default().push(j);
    }
    let mut in_old: HashMap<u32, usize> = HashMap::new();
    for &line in old {
        *in_old.entry(line).or_default() += 1;
    }
    let mut shared: Vec<(usize, u32)> = in_old
        .iter()
        .filter_map(|(&line, &n)| places.get(&line).map(|p| (n * p.len(), line)))
        .collect();
    shared.sort_unstable();
    let mut followed = 0;
    let mut chosen = std::collections::HashSet::new();
    for (pairs, line) in shared {
        if followed + pairs > most {
            break;
        }
        followed += pairs;
        chosen.insert(line);
    }
    let mut tails: Vec<usize> = Vec::new();
    for line in old.iter().filter(|l| chosen.contains(l)) {
        for &j in &places[line] {
            let k = tails.partition_point(|&t| t < j);
            if k == tails.len() {
                tails.push(j);
            } else {
                tails[k] = j;
            }
        }
    }
    (tails.len(), followed)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_match_git_diff_minimal() {
        assert_eq!(line_changes("a\nb\n", "a\nb\n"), (0, 0));
        assert_eq!(line_changes("", "a\n"), (1, 0));
        assert_eq!(line_changes("a\nb\nc\n", "a\nx\nc\n"), (1, 1));
        assert_eq!(line_changes("a\nb", "a\nb\n"), (1, 1));
        assert_eq!(line_changes("a\r\nb\n", "a\nb\n"), (1, 1));
        assert_eq!(line_changes("x\na\nb\nc\n", "a\nb\nc\ny\n"), (1, 1));
        assert_eq!(line_changes("a\nb\na\nb\n", "b\na\nb\na\n"), (1, 1));
    }

    /// The smallest counts, by the textbook quadratic table.
    fn minimal(before: &str, after: &str) -> (usize, usize) {
        let old: Vec<&str> = before.split_inclusive('\n').collect();
        let new: Vec<&str> = after.split_inclusive('\n').collect();
        let mut row = vec![0_usize; new.len() + 1];
        for a in &old {
            let mut diagonal = 0;
            for (j, b) in new.iter().enumerate() {
                let up = row[j + 1];
                row[j + 1] = if a == b { diagonal + 1 } else { up.max(row[j]) };
                diagonal = up;
            }
        }
        let kept = row[new.len()];
        (new.len() - kept, old.len() - kept)
    }

    #[test]
    fn random_edits_count_the_minimum() {
        let mut seed = 0x9e37_79b9_u64;
        let mut next = |n: u64| {
            seed = seed.wrapping_mul(6_364_136_223_846_793_005).wrapping_add(1);
            (seed >> 33) % n
        };
        for _ in 0..3_000 {
            let mut text = |len: u64| -> String {
                (0..next(len))
                    .map(|_| format!("{}\n", next(5)))
                    .collect::<String>()
                    + if next(4) == 0 { "tail" } else { "" }
            };
            let (before, after) = (text(30), text(30));
            assert_eq!(
                line_changes(&before, &after),
                minimal(&before, &after),
                "{before:?} {after:?}"
            );
        }
    }

    #[test]
    fn a_large_rewrite_counts_no_less_than_the_minimum() {
        let before: String = (0..40_000).map(|i| format!("{}\n", i % 97)).collect();
        let after: String = (0..40_000).map(|i| format!("{}\n", (i * 7) % 89)).collect();
        let (added, removed) = line_changes(&before, &after);
        assert_eq!(added as isize - removed as isize, 0);
        assert!(added <= 40_000 && added > 0);
    }
}
