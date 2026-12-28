//! Count the lines an edit added and removed, as `git diff --minimal --numstat` does.
use std::collections::{HashMap, HashSet};

const LINES_PER_STEP: usize = 1800;
const STEPS: usize = 2_000_000;
const MASK_BITS: usize = 1 << 28;
const PAIRS: usize = 1_000_000;
const WORD: usize = 64;

/// Count `(added, removed)` lines. A newline is part of the line, so changing
/// only the final newline counts as a replacement. Above the exact-search
/// budget the counts can be higher than a minimal diff, but never lower.
#[must_use]
pub fn line_changes(before: &str, after: &str) -> (u64, u64) {
    count(before, after, STEPS, MASK_BITS, PAIRS)
}

fn count(before: &str, after: &str, steps: usize, bits: usize, pairs: usize) -> (u64, u64) {
    if before == after {
        return (0, 0);
    }
    let mut old: Vec<_> = before.split_inclusive('\n').collect();
    let mut new: Vec<_> = after.split_inclusive('\n').collect();
    let (n, m) = (old.len(), new.len());
    let (old, new, ends) = reduce(&mut old, &mut new);
    let kept = ends.saturating_add(
        exact(old, new, steps, bits).unwrap_or_else(|| anchored(old, new, steps, bits, pairs)),
    );
    let lines = |all: usize| u64::try_from(all.saturating_sub(kept)).unwrap_or(u64::MAX);
    (lines(m), lines(n))
}

fn shared_ends(old: &[&str], new: &[&str]) -> (usize, usize) {
    let head = old.iter().zip(new).take_while(|(a, b)| a == b).count();
    let tail = old
        .iter()
        .skip(head)
        .rev()
        .zip(new.iter().skip(head).rev())
        .take_while(|(a, b)| a == b)
        .count();
    (head, tail)
}

// A line unique to one side cannot be matched. Dropping it may expose more shared ends.
fn reduce<'a, 'text>(
    old: &'a mut Vec<&'text str>,
    new: &'a mut Vec<&'text str>,
) -> (&'a [&'text str], &'a [&'text str], usize) {
    let (head, tail) = shared_ends(old, new);
    if head.saturating_add(tail) == old.len().min(new.len()) {
        return (&[], &[], head.saturating_add(tail));
    }
    old.truncate(old.len().saturating_sub(tail));
    new.truncate(new.len().saturating_sub(tail));
    old.drain(..head);
    new.drain(..head);
    let left: HashSet<_> = old.iter().copied().collect();
    let right: HashSet<_> = new.iter().copied().collect();
    old.retain(|line| right.contains(line));
    new.retain(|line| left.contains(line));
    let (head2, tail2) = shared_ends(old, new);
    let trimmed = |len: usize| head2..len.saturating_sub(tail2);
    (
        old.get(trimmed(old.len())).unwrap_or_default(),
        new.get(trimmed(new.len())).unwrap_or_default(),
        head.saturating_add(tail)
            .saturating_add(head2)
            .saturating_add(tail2),
    )
}

fn cost(old: &[&str], new: &[&str]) -> usize {
    let (n, m) = (old.len(), new.len());
    n.min(m)
        .saturating_mul((n.max(m) / LINES_PER_STEP).saturating_add(1))
}

fn exact(old: &[&str], new: &[&str], budget: usize, bits: usize) -> Option<usize> {
    if old.is_empty() || new.is_empty() {
        return Some(0);
    }
    let steps = cost(old, new);
    let most = steps.min(budget) / 2;
    if triangular(old.len().abs_diff(new.len())) <= most
        && let Some(kept) = myers(old, new, most)
    {
        return Some(kept);
    }
    if steps > budget {
        return None;
    }
    bit_parallel(old, new, bits)
}

fn triangular(d: usize) -> usize {
    d.saturating_add(1).saturating_mul(d.saturating_add(2)) / 2
}

// Cost each diagonal, and one step per eight equal lines it traverses.
#[expect(
    clippy::arithmetic_side_effects,
    reason = "Diagonal indices are bounded by the step budget and line indices by slice lengths"
)]
fn myers(old: &[&str], new: &[&str], budget: usize) -> Option<usize> {
    let (n, m) = (old.len(), new.len());
    let limit = (n + m).min((2 * budget).isqrt() + 1);
    let offset = limit + 1;
    let mut reach = vec![0; 2 * limit + 3];
    let mut walked: usize = 0;
    for d in 0..=limit {
        let (low, high) = (offset - d, offset + d);
        for k in (low..=high).step_by(2) {
            let (left, right) = (*reach.get(k - 1)?, *reach.get(k + 1)?);
            let start = if k == low || (k != high && left < right) {
                right
            } else {
                left + 1
            };
            let x = snake(old, new, start, start + offset - k);
            if x >= n && x + offset - k >= m {
                return Some((n + m - d) / 2);
            }
            *reach.get_mut(k)? = x;
            walked = walked.saturating_add(x - start);
        }
        if triangular(d).saturating_add(walked / 8) > budget {
            break;
        }
    }
    None
}

fn snake(old: &[&str], new: &[&str], x: usize, y: usize) -> usize {
    let same = old
        .iter()
        .skip(x)
        .zip(new.iter().skip(y))
        .take_while(|(a, b)| a == b)
        .count();
    x.saturating_add(same)
}

#[derive(Debug)]
enum Mask {
    Single(usize),
    Repeated(Vec<u64>),
}

impl Mask {
    fn word(&self, index: usize) -> u64 {
        match self {
            Self::Single(bit) if bit / WORD == index => 1 << (bit % WORD),
            Self::Single(_) => 0,
            Self::Repeated(words) => words.get(index).copied().unwrap_or_default(),
        }
    }
}

fn masks<'a>(lines: &[&'a str], bits: usize) -> Option<HashMap<&'a str, Mask>> {
    use std::collections::hash_map::Entry;
    let width = lines.len().div_ceil(WORD);
    let mut remaining = bits;
    let mut masks = HashMap::new();
    for (j, &line) in lines.iter().enumerate() {
        match masks.entry(line) {
            Entry::Vacant(slot) => {
                slot.insert(Mask::Single(j));
            }
            Entry::Occupied(mut slot) => {
                let mask = slot.get_mut();
                if let Mask::Single(first) = *mask {
                    remaining = remaining.checked_sub(lines.len())?;
                    let mut words = vec![0; width];
                    *words.get_mut(first / WORD)? = 1 << (first % WORD);
                    *mask = Mask::Repeated(words);
                }
                if let Mask::Repeated(words) = mask {
                    *words.get_mut(j / WORD)? |= 1 << (j % WORD);
                }
            }
        }
    }
    Some(masks)
}

// Hyyrö's bit-parallel row: row = (row + match) | (row - match), where
// match holds only bits set in row. Carries and borrows cross word boundaries.
fn bit_parallel<'a>(old: &[&'a str], new: &[&'a str], bits: usize) -> Option<usize> {
    let (old, new) = if old.len() <= new.len() {
        (old, new)
    } else {
        (new, old)
    };
    let masks = masks(new, bits)?;
    let mut row = vec![u64::MAX; new.len().div_ceil(WORD)];
    for mask in old.iter().filter_map(|line| masks.get(line)) {
        let (mut carry, mut borrow) = (false, false);
        for (i, word) in row.iter_mut().enumerate() {
            let matched = mask.word(i) & *word;
            let sum = word.carrying_add(matched, carry);
            let difference = word.borrowing_sub(matched, borrow);
            *word = sum.0 | difference.0;
            (carry, borrow) = (sum.1, difference.1);
        }
    }
    if let Some(last) = row.last_mut() {
        *last &= u64::MAX >> (new.len().wrapping_neg() % WORD);
    }
    let unmatched: usize = row
        .iter()
        .map(|word| usize::try_from(word.count_ones()).unwrap_or_default())
        .sum();
    Some(new.len().saturating_sub(unmatched))
}

fn frequencies<'a>(lines: &[&'a str]) -> HashMap<&'a str, usize> {
    let mut counts = HashMap::new();
    for &line in lines {
        let count = counts.entry(line).or_insert(0_usize);
        *count = count.saturating_add(1);
    }
    counts
}

fn unique_anchors(old: &[&str], new: &[&str]) -> Vec<(usize, usize)> {
    let (left, right) = (frequencies(old), frequencies(new));
    let where_new: HashMap<_, _> = new
        .iter()
        .enumerate()
        .filter(|&(_, line)| right.get(*line) == Some(&1))
        .map(|(i, &line)| (line, i))
        .collect();
    let pairs: Vec<_> = old
        .iter()
        .enumerate()
        .filter(|&(_, line)| left.get(*line) == Some(&1))
        .filter_map(|(i, line)| where_new.get(line).map(|&j| (i, j)))
        .collect();
    let (mut tails, mut ends, mut parents) = (Vec::new(), Vec::new(), Vec::new());
    for (p, &(_, j)) in pairs.iter().enumerate() {
        let k = extend(&mut tails, j);
        parents.push(
            k.checked_sub(1)
                .and_then(|previous| ends.get(previous).copied()),
        );
        store(&mut ends, k, p);
    }
    let mut anchors = Vec::new();
    let mut cursor = ends.last().copied();
    while let Some(p) = cursor {
        let Some(&pair) = pairs.get(p) else {
            break;
        };
        anchors.push(pair);
        cursor = parents.get(p).copied().flatten();
    }
    anchors.reverse();
    anchors
}

// Split by patience anchors; spend shared budgets across gaps, not per gap.
fn anchored(old: &[&str], new: &[&str], mut steps: usize, bits: usize, mut pairs: usize) -> usize {
    let anchors = unique_anchors(old, new);
    let has_anchors = !anchors.is_empty();
    let mut kept = anchors.len();
    let (mut i0, mut j0) = (0, 0);
    for (i, j) in anchors.into_iter().chain([(old.len(), new.len())]) {
        let (mut left, mut right) = (
            old.get(i0..i).unwrap_or_default().to_vec(),
            new.get(j0..j).unwrap_or_default().to_vec(),
        );
        let (left, right, ends) = reduce(&mut left, &mut right);
        kept = kept.saturating_add(ends);
        if !left.is_empty() && !right.is_empty() {
            let found = has_anchors
                .then(|| exact(left, right, steps, bits))
                .flatten();
            steps = steps.saturating_sub(cost(left, right));
            kept = kept.saturating_add(found.unwrap_or_else(|| sparse(left, right, &mut pairs)));
        }
        (i0, j0) = (i.saturating_add(1), j.saturating_add(1));
    }
    kept
}

// Hunt–Szymanski on the rarest lines, following at most the remaining pairs of matches.
fn sparse(old: &[&str], new: &[&str], budget: &mut usize) -> usize {
    let (left, right) = (frequencies(old), frequencies(new));
    let mut shared: Vec<_> = left
        .into_iter()
        .filter_map(|(line, count)| {
            right
                .get(line)
                .map(|&other| (count.saturating_mul(other), line))
        })
        .collect();
    // Resolve equal frequencies by line text; set iteration can vary per process.
    shared.sort_unstable();
    let mut where_new: HashMap<_, Vec<_>> = HashMap::new();
    for (pairs, line) in shared {
        let Some(remaining) = budget.checked_sub(pairs) else {
            break;
        };
        *budget = remaining;
        where_new.insert(line, Vec::new());
    }
    for (j, line) in new.iter().enumerate().rev() {
        if let Some(places) = where_new.get_mut(line) {
            places.push(j);
        }
    }
    let mut tails = Vec::new();
    for &j in old.iter().filter_map(|line| where_new.get(line)).flatten() {
        extend(&mut tails, j);
    }
    tails.len()
}

fn extend(tails: &mut Vec<usize>, value: usize) -> usize {
    let slot = tails.partition_point(|&last| last < value);
    store(tails, slot, value);
    slot
}

fn store(items: &mut Vec<usize>, slot: usize, value: usize) {
    if let Some(item) = items.get_mut(slot) {
        *item = value;
    } else {
        items.push(value);
    }
}

#[cfg(test)]
mod tests;
