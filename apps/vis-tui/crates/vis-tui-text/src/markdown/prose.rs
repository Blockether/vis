use super::{Inline, InlineStyle, Line, plain};
use crate::{graphemes, width};
use std::{cell::RefCell, collections::HashMap, ops::Range};

pub(super) fn blank_char(ch: char) -> bool {
    matches!(ch, '\u{0009}'..='\u{000d}' | '\u{001c}'..='\u{0020}' | '\u{1680}' | '\u{2000}'..='\u{2006}' | '\u{2008}'..='\u{200a}' | '\u{2028}' | '\u{2029}' | '\u{205f}' | '\u{3000}')
}

pub(super) fn blank(s: &str) -> bool {
    s.chars().all(blank_char)
}

fn width_of(runs: &[Inline]) -> usize {
    runs.iter().map(|r| width(&r.text)).sum()
}

fn atoms(
    Inline {
        text,
        style,
        href,
        hard_break,
    }: &Inline,
) -> Vec<Inline> {
    if *hard_break || blank(text) {
        return vec![Inline {
            text: text.clone(),
            style: *style,
            href: href.clone(),
            hard_break: *hard_break,
        }];
    }
    let mut out = Vec::new();
    let mut rest = text.as_str();
    while let Some(c) = rest.chars().next() {
        let end = if matches!(c, ' ' | '\t') {
            rest.find(|x| !matches!(x, ' ' | '\t'))
                .unwrap_or(rest.len())
        } else if blank_char(c) {
            rest = &rest[c.len_utf8()..];
            continue;
        } else {
            rest.find(blank_char).unwrap_or(rest.len())
        };
        out.push(Inline {
            text: rest[..end].to_owned(),
            style: *style,
            href: href.clone(),
            hard_break: false,
        });
        rest = &rest[end..];
    }
    out
}

pub(super) fn greedy(
    runs: &[Inline],
    cols: usize,
    first: &[Inline],
    hanging: &[Inline],
) -> Vec<Line> {
    let mut lines = Vec::new();
    let mut current = first.to_vec();
    let cont = width_of(hanging);
    let mut prefix = width_of(first);
    let mut used = prefix;
    let mut emit = |current: &mut Vec<_>, used: &mut usize, prefix: &mut usize, wrap| {
        lines.push(Line {
            runs: std::mem::take(current),
            wrap,
            ..Line::default()
        });
        *current = hanging.to_vec();
        *used = cont;
        *prefix = cont;
    };
    let mut continuation = false;
    for atom in runs.iter().flat_map(atoms) {
        if atom.hard_break {
            emit(&mut current, &mut used, &mut prefix, false);
            continuation = true;
        } else {
            let w = width(&atom.text);
            if blank(&atom.text) {
                if !continuation || used > prefix {
                    current.push(atom);
                    used += w;
                }
            } else if used + w <= cols {
                current.push(atom);
                used += w;
            } else if used == prefix {
                current.push(atom);
                emit(&mut current, &mut used, &mut prefix, true);
                continuation = true;
            } else {
                emit(&mut current, &mut used, &mut prefix, true);
                continuation = true;
                current.push(atom);
                used += w;
            }
        }
    }
    if used > prefix {
        lines.push(Line {
            runs: current,
            ..Line::default()
        });
    }
    lines
}

fn source_runs(runs: &[Inline]) -> (String, Vec<Range<usize>>) {
    let mut joined = String::new();
    let mut ranges = Vec::with_capacity(runs.len());
    for run in runs {
        let start = joined.len();
        joined.push_str(&run.text);
        ranges.push(start..joined.len());
    }
    (joined, ranges)
}

fn clip(
    runs: &[Inline],
    ranges: &[Range<usize>],
    range: Range<usize>,
    prefix: &[Inline],
) -> Vec<Inline> {
    let mut out = prefix.to_vec();
    let start = ranges.partition_point(|r| r.end <= range.start);
    for (run, r) in runs[start..].iter().zip(&ranges[start..]) {
        if r.start >= range.end {
            break;
        }
        let a = r.start.max(range.start) - r.start;
        let b = r.end.min(range.end) - r.start;
        if a < b {
            out.push(Inline {
                text: run.text[a..b].to_owned(),
                style: run.style,
                href: run.href.clone(),
                hard_break: false,
            });
        }
    }
    out
}

#[derive(Clone, Copy)]
struct Break {
    end: usize,
    next: usize,
}

fn code_breaks(text: &str, runs: &[Inline], ranges: &[Range<usize>]) -> Vec<Break> {
    let mut out = Vec::new();
    let mut pos = 0;
    let mut part = 0;
    let mut was_code = false;
    let mut gap = None;
    for (g, _) in graphemes(text) {
        while part < ranges.len() && pos >= ranges[part].end {
            part += 1;
        }
        let is_code = runs.get(part).is_some_and(|r| r.style.code);
        if blank(g) {
            if pos > 0 && gap.is_none() {
                gap = Some(pos);
            }
        } else if let Some(end) = gap.take() {
            out.push(Break { end, next: pos });
        } else if pos > 0 && is_code && was_code {
            out.push(Break {
                end: pos,
                next: pos,
            });
        }
        pos += g.len();
        was_code = is_code;
    }
    out
}

fn break_code(text: &str, breaks: &[Break], initial: usize, cont: usize) -> Vec<Range<usize>> {
    let mut out = Vec::new();
    let mut rest = breaks;
    let mut start = 0;
    let mut fit: Option<Break> = None;
    let mut available = initial;
    loop {
        let Some((&next, more)) = rest.split_first() else {
            if let Some(last) = fit
                && width(&text[start..]) > available
            {
                out.push(start..last.end);
                start = last.next;
            }
            out.push(start..text.len());
            return out;
        };
        if width(&text[start..next.end]) <= available {
            fit = Some(next);
            rest = more;
        } else if let Some(last) = fit.take() {
            out.push(start..last.end);
            start = last.next;
            available = cont;
        } else {
            out.push(start..next.end);
            start = next.next;
            rest = more;
            available = cont;
        }
    }
}

// The terminal optimizer leaves these scripts to the greedy path. It does not
// split long words except at explicit hyphens.
fn is_prose(text: &str) -> bool {
    text.encode_utf16().count() <= 16_384
        && !text.starts_with(' ')
        && !text.ends_with(' ')
        && !text.contains("  ")
        && text.split(' ').take(401).count() <= 400
        && text.bytes().filter(|&b| b == b'-').take(129).count() <= 128
        && !text.chars().any(|c| {
            c.is_control()
                || matches!(c,
            '\u{0590}'..='\u{08ff}' | '\u{0e00}'..='\u{0eff}' | '\u{1000}'..='\u{109f}'
            | '\u{1100}'..='\u{11ff}' | '\u{1780}'..='\u{17ff}' | '\u{200e}'..='\u{200f}'
            | '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}' | '\u{2e80}'..='\u{2fff}'
            | '\u{3040}'..='\u{30ff}' | '\u{31f0}'..='\u{31ff}' | '\u{3400}'..='\u{9fff}'
            | '\u{a960}'..='\u{a97f}' | '\u{aa60}'..='\u{aa7f}' | '\u{ac00}'..='\u{d7ff}'
            | '\u{f900}'..='\u{faff}' | '\u{fb1d}'..='\u{fdff}' | '\u{fe70}'..='\u{feff}'
            | '\u{ff66}'..='\u{ff9f}' | '\u{20000}'..='\u{3ffff}')
        })
}

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
struct Shape {
    end_width: usize,
    next_width: usize,
    word: usize,
    hyphen: bool,
}

#[derive(Clone, Copy)]
struct Candidate {
    point: Break,
    shape: Shape,
}

#[derive(Hash, PartialEq, Eq)]
struct WrapKey {
    initial: usize,
    continuation: usize,
    points: Vec<Shape>,
}

thread_local! {
    static BREAKS: RefCell<HashMap<WrapKey, Vec<usize>>> = RefCell::default();
}

fn candidates(text: &str) -> Vec<Candidate> {
    let mut breaks = vec![Candidate {
        point: Break { end: 0, next: 0 },
        shape: Shape {
            end_width: 0,
            next_width: 0,
            word: 0,
            hyphen: false,
        },
    }];
    let mut start = 0;
    let mut cols = 0;
    for (word, body) in text.split(' ').enumerate() {
        for (h, hyphen) in body.match_indices(['-', '‐']) {
            let part = h + hyphen.len();
            if body[..h]
                .chars()
                .next_back()
                .is_some_and(char::is_alphanumeric)
                && body[part..]
                    .chars()
                    .next()
                    .is_some_and(char::is_alphanumeric)
            {
                let w = cols + width(&body[..part]);
                let point = Break {
                    end: start + part,
                    next: start + part,
                };
                breaks.push(Candidate {
                    point,
                    shape: Shape {
                        end_width: w,
                        next_width: w,
                        word,
                        hyphen: true,
                    },
                });
            }
        }
        let end = start + body.len();
        cols += width(body);
        let next = if end < text.len() { end + 1 } else { end };
        let next_width = cols + usize::from(next != end);
        breaks.push(Candidate {
            point: Break { end, next },
            shape: Shape {
                end_width: cols,
                next_width,
                word: word + 1,
                hyphen: false,
            },
        });
        start = next;
        cols = next_width;
    }
    breaks
}

fn line_cost(
    measure: usize,
    natural: usize,
    gaps: usize,
    last: bool,
    emergency: bool,
) -> (f64, usize) {
    let delta = if last && natural <= measure {
        0.0
    } else {
        measure as f64 - natural as f64
    };
    let gaps = gaps as f64;
    let capacity = if delta < 0.0 { 0.0 } else { gaps * 0.6 };
    // In the normal pass, overfull lines fail and underfull lines must fit
    // within the cubic badness cutoff of two. Reject before computing the cost.
    const CUBE_ROOT_TWO: f64 = 1.259_921_049_894_873_2;
    if !emergency && (delta < 0.0 || delta > capacity * CUBE_ROOT_TWO + 0.01) {
        return (f64::INFINITY, 0);
    }
    let ratio = if capacity != 0.0 {
        (delta.abs() / capacity).min(1.0)
    } else {
        0.0
    };
    let residual = delta - delta.signum() * ratio * capacity;
    let cost_ratio = if emergency && delta > 0.0 {
        delta / (capacity + (measure as f64 * 0.15).min(gaps)).max(1.0)
    } else {
        ratio + residual.abs() / capacity.max(gaps.max(1.0))
    };
    let relaxed_residual = if gaps > 0.0 && delta > 0.0 {
        0.0
    } else {
        residual
    };
    let fitness = if delta < 0.0 {
        0
    } else if delta <= capacity * 0.5 {
        1
    } else if delta <= capacity {
        2
    } else {
        3
    };
    let failure = if relaxed_residual < -0.01 {
        1e6 + relaxed_residual * relaxed_residual * 1e4
    } else if relaxed_residual > 0.01 {
        1e4 + relaxed_residual * relaxed_residual * 100.0
    } else {
        0.0
    };
    let cost = 1.0
        + 100.0 * (cost_ratio * cost_ratio * cost_ratio) * if delta < 0.0 { 2.0 } else { 1.0 }
        + failure;
    (cost, fitness)
}

#[derive(Clone, Copy)]
struct Cost {
    total: f64,
    previous: (usize, usize),
}

fn solve(
    nodes: &[Shape],
    initial: usize,
    cont: usize,
    emergency: bool,
    fits_only: bool,
) -> Option<Vec<usize>> {
    let n = nodes.len();
    let mut costs = vec![
        [Cost {
            total: f64::INFINITY,
            previous: (0, 0)
        }; 4];
        n
    ];
    costs[0][1].total = 0.0;
    let mut reachable = vec![0];
    for (end, b) in nodes.iter().enumerate().skip(1) {
        for &start in reachable.iter().rev() {
            let a = nodes[start];
            let measure = if start == 0 { initial } else { cont };
            let natural = b.end_width - a.next_width;
            let gaps = b.word.saturating_sub(a.word + usize::from(!b.hyphen));
            if fits_only && natural > initial.max(cont) {
                break;
            }
            if fits_only && natural > measure {
                continue;
            }
            let (line, fitness) = line_cost(measure, natural, gaps, end == n - 1, emergency);
            if !line.is_finite() {
                continue;
            }
            let line = line + if b.hyphen { 20.0 } else { 0.0 };
            for previous in 0usize..4 {
                let adjacent = if start > 0 && previous.abs_diff(fitness) > 1 {
                    100.0
                } else {
                    0.0
                };
                let total = costs[start][previous].total + line + adjacent;
                if total < costs[end][fitness].total {
                    costs[end][fitness] = Cost {
                        total,
                        previous: (start, previous),
                    };
                }
            }
        }
        if costs[end].iter().any(|c| c.total.is_finite()) {
            reachable.push(end);
        }
    }
    let mut end = n - 1;
    let (mut slot, best) = costs[end]
        .iter()
        .enumerate()
        .min_by(|a, b| a.1.total.total_cmp(&b.1.total))?;
    // Every overfull edge costs more than a million. A cheaper fitting
    // path also wins the unrestricted pass, with the same tie order.
    if !best.total.is_finite() || (emergency && fits_only && best.total >= 1e6) {
        return None;
    }
    let mut out = Vec::new();
    while end != 0 {
        let (start, previous) = costs[end][slot].previous;
        if nodes[end].end_width - nodes[start].next_width > if start == 0 { initial } else { cont }
        {
            return Some(Vec::new());
        }
        out.push(end);
        end = start;
        slot = previous;
    }
    out.reverse();
    Some(out)
}

fn optimize(text: &str, initial: usize, cont: usize) -> Option<Vec<Range<usize>>> {
    if text.is_empty() || !is_prose(text) {
        return None;
    }
    if width(text) <= initial {
        return Some(std::iter::once(0..text.len()).collect());
    }
    let points = candidates(text);
    let key = WrapKey {
        initial,
        continuation: cont,
        points: points.iter().map(|p| p.shape).collect(),
    };
    if key.points.len() > 128 {
        return cuts(&points, &choose_breaks(&key));
    }
    BREAKS.with_borrow_mut(|cache| {
        if let Some(path) = cache.get(&key) {
            return cuts(&points, path);
        }
        let path = choose_breaks(&key);
        if cache.len() >= 128 {
            cache.clear();
        }
        let result = cuts(&points, &path);
        cache.insert(key, path);
        result
    })
}

// The solver depends only on break column positions, word counts and hyphens.
// Convert its cached break indices back to byte ranges in each source string.
fn cuts(points: &[Candidate], path: &[usize]) -> Option<Vec<Range<usize>>> {
    (!path.is_empty()).then(|| {
        std::iter::once(&0)
            .chain(path)
            .zip(path)
            .map(|(&start, &end)| points[start].point.next..points[end].point.end)
            .collect()
    })
}

fn choose_breaks(key: &WrapKey) -> Vec<usize> {
    let WrapKey {
        initial,
        continuation,
        points,
    } = key;
    solve(points, *initial, *continuation, false, true)
        .or_else(|| solve(points, *initial, *continuation, true, true))
        .or_else(|| solve(points, *initial, *continuation, true, false))
        .unwrap_or_default()
}

fn segment(runs: &[Inline], cols: usize, first: &[Inline], hanging: &[Inline]) -> Vec<Line> {
    let init = cols.saturating_sub(width_of(first));
    let cont = cols.saturating_sub(width_of(hanging));
    if init == 0 || cont == 0 {
        return greedy(runs, cols, first, hanging);
    }
    let (text, ranges) = source_runs(runs);
    let cuts = if runs.iter().any(|r| r.style.code) {
        Some(break_code(
            &text,
            &code_breaks(&text, runs, &ranges),
            init,
            cont,
        ))
    } else {
        optimize(&text, init, cont)
    };
    let Some(cuts) = cuts else {
        return greedy(runs, cols, first, hanging);
    };
    let len = cuts.len();
    cuts.into_iter()
        .enumerate()
        .map(|(i, cut)| {
            let runs = clip(runs, &ranges, cut, if i == 0 { first } else { hanging });
            Line {
                runs,
                wrap: i + 1 != len,
                optimized: true,
                ..Line::default()
            }
        })
        .collect()
}

pub(super) fn wrap(
    runs: &[Inline],
    cols: usize,
    first: &[Inline],
    hanging: &[Inline],
) -> Vec<Line> {
    let parts: Vec<_> = runs.split(|r| r.hard_break).collect();
    let mut lines = Vec::new();
    for (i, part) in parts.iter().enumerate() {
        let prefix = if i == 0 { first } else { hanging };
        if part.is_empty() {
            if i + 1 != parts.len() {
                lines.push(Line {
                    runs: prefix.to_vec(),
                    ..Line::default()
                });
            }
        } else {
            lines.extend(segment(part, cols, prefix, hanging));
        }
    }
    lines
}

pub(super) fn run(text: impl Into<String>) -> Inline {
    Inline {
        text: text.into(),
        style: InlineStyle::default(),
        ..plain()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cached_breaks_use_the_current_sources_byte_positions() {
        let first = "alpha h-ello wide word cool word hello world";
        let second = "άλφαx h‐ello wide word cool word hello world";
        let a = candidates(first);
        let b = candidates(second);
        assert_eq!(
            a.iter().map(|p| p.shape).collect::<Vec<_>>(),
            b.iter().map(|p| p.shape).collect::<Vec<_>>()
        );
        for text in [first, second] {
            let points = candidates(text);
            let key = WrapKey {
                initial: 14,
                continuation: 13,
                points: points.iter().map(|p| p.shape).collect(),
            };
            let expected = cuts(&points, &choose_breaks(&key));
            assert_eq!(optimize(text, 14, 13), expected);
        }
    }

    #[test]
    fn bounded_emergency_uses_the_same_breaks_as_the_full_pass() {
        let mut state = 0x1829_u32;
        let mut word_len = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            1 + ((state >> 23) % 31) as usize
        };
        let words = ["word", "hy-phen", "wide‐space", "extraordinarily long"];
        for n in 3..48 {
            let text = (0..n)
                .map(|i| {
                    if i % 3 == 0 {
                        words[i % words.len()].into()
                    } else {
                        "x".repeat(word_len())
                    }
                })
                .collect::<Vec<_>>()
                .join(" ");
            let points: Vec<_> = candidates(&text).into_iter().map(|p| p.shape).collect();
            for first in [1, 12, 24, 31, 48, 70] {
                for cont in [8, 24, 35, 80] {
                    let full = solve(&points, first, cont, true, false);
                    if let Some(bounded) = solve(&points, first, cont, true, true) {
                        assert_eq!(Some(bounded), full, "{first}/{cont}: {text}");
                    }
                }
            }
        }
    }
}
