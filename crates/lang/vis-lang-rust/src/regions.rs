//! The parts of a line that never ran, from the JSON report of `llvm-cov`.
//!
//! A line counts when one part of it ran, so `if a { return b; }` counts without the return.
use serde::{Deserialize, de::IgnoredAny};
use std::{collections::HashMap, path::Path};
use vis_lang::{CoverageGap, CoverageResult, GapKind, coverage};

#[derive(Deserialize)]
struct Report {
    data: Vec<Data>,
}

#[derive(Deserialize)]
struct Data {
    files: Vec<File>,
}

#[derive(Deserialize)]
struct File {
    filename: String,
    segments: Vec<Segment>,
}

/// From this place to the next segment, the code ran `count` times. LLVM writes it as a row:
/// line, column, count, whether it has a count, whether a region starts, whether it is a gap
/// between regions. Both numbers of the place start at 1, and a column is a byte.
#[derive(Clone, Copy, Deserialize)]
struct Segment(u32, u32, u64, bool, IgnoredAny, bool);

impl Segment {
    const fn never_ran(self) -> bool {
        let Self(_, _, count, has_count, _, is_between) = self;
        has_count && count == 0 && !is_between
    }
}

/// Add the parts of lines that never ran to the files of `found`, which are in `root`.
pub(crate) fn add_to(found: &mut CoverageResult, root: &Path, report: &str) -> Result<(), String> {
    let report: Report = serde_json::from_str(report)
        .map_err(|error| format!("llvm-cov wrote an unknown report: {error}"))?;
    let real = |path: &Path| vis_lang::fs::canonicalize(path).unwrap_or_else(|_| path.into());
    let measured = report.data.into_iter().flat_map(|data| data.files);
    let measured: HashMap<_, _> = measured
        .map(|file| (real(&root.join(file.filename)), file.segments))
        .collect();
    for file in &mut found.files {
        let path = real(&root.join(&file.path));
        let Some(segments) = measured.get(&path) else {
            continue;
        };
        let parts = parts(segments, &file.gaps, &coverage::source(&path));
        file.gaps.extend(parts);
        file.gaps
            .sort_by_key(|gap| (gap.line, gap.kind != GapKind::Line));
    }
    Ok(())
}

/// The parts that never ran and are in no line gap.
fn parts(segments: &[Segment], gaps: &[CoverageGap], source: &[String]) -> Vec<CoverageGap> {
    let ends = segments.iter().skip(1);
    let pairs = segments.iter().zip(ends);
    let parts = pairs.filter(|(start, _)| start.never_ran());
    let parts = parts.filter_map(|(start, end)| {
        let (Segment(line, column, ..), Segment(end_line, end_column, ..)) = (*start, *end);
        let is_known = gaps
            .iter()
            .any(|gap| gap.kind == GapKind::Line && gap.line <= end_line && line <= gap.end_line);
        if is_known {
            return None;
        }
        let at = |number: u32| usize::try_from(number).ok()?.checked_sub(1);
        let text = source.get(at(line)?)?;
        let end = if end_line == line {
            at(end_column)?
        } else {
            text.len()
        };
        let text = text.get(at(column)?..end)?.trim();
        // The `?` of a call that never failed. Almost each function has one.
        if matches!(text, "" | "?") {
            return None;
        }
        Some(CoverageGap {
            line,
            end_line,
            kind: GapKind::Expression,
            detail: coverage::source_line(&[text.to_owned()], 1),
        })
    });
    parts.collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_part_of_a_line_that_never_ran_is_a_gap() {
        let source = [
            "    if a { return b; }",
            "    c()?;",
            "    if d {",
            "        e();",
            "    }",
        ];
        let source = source.map(str::to_owned);
        let ran = |line, column| Segment(line, column, 1, true, IgnoredAny, false);
        let never = |line, column| Segment(line, column, 0, true, IgnoredAny, false);
        let segments = [
            ran(1, 5),
            never(1, 12),
            ran(1, 23),
            never(2, 8),
            ran(2, 9),
            never(3, 10),
            ran(5, 6),
        ];
        let line = CoverageGap {
            line: 4,
            end_line: 4,
            ..CoverageGap::default()
        };
        assert_eq!(line.kind, GapKind::Line);
        let found = parts(&segments, &[line], &source);
        let found: Vec<_> = found
            .iter()
            .map(|gap| (gap.line, gap.end_line, gap.detail.as_str()))
            .collect();
        assert_eq!(found, [(1, 1, "return b; }")]);
    }
}
