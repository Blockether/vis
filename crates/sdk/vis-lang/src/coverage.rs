//! Coverage of a test run from an lcov report, which most coverage tools can write.

use crate::{CoverageGap, CoverageResult, FileCoverage, GapKind};
use std::{
    collections::BTreeMap,
    path::{Component, Path, PathBuf},
};

/// How much of the text of a line a gap keeps.
const DETAIL_LIMIT: usize = 100;

/// What an lcov report says about one source file. Records of the same file add up.
#[derive(Default)]
struct Points {
    /// How often each line ran.
    lines: BTreeMap<u32, u64>,
    /// How often each branch was taken, by its line and its place in the report.
    branches: BTreeMap<(u32, String), u64>,
}

impl Points {
    /// Read `DA:<line>,<hits>` or `BRDA:<line>,<block>,<branch>,<hits>`. The hits of a branch
    /// that was never reached are `-`.
    fn read(&mut self, row: &str) -> Option<()> {
        let add = |count: &mut u64, hits: &str| {
            *count = count.saturating_add(hits.parse().unwrap_or(0));
        };
        if let Some(line) = row.strip_prefix("DA:") {
            // A checksum can follow the hits.
            let mut parts = line.split(',');
            let line = parts.next()?.parse().ok()?;
            add(self.lines.entry(line).or_default(), parts.next()?);
        } else if let Some(branch) = row.strip_prefix("BRDA:") {
            let (line, rest) = branch.split_once(',')?;
            let (branch, hits) = rest.rsplit_once(',')?;
            let key = (line.parse().ok()?, branch.to_owned());
            add(self.branches.entry(key).or_default(), hits);
        }
        Some(())
    }

    /// Each branch that never ran, on a line that did.
    fn branch_gaps(&self, source: &[String]) -> Vec<CoverageGap> {
        let mut gaps = Vec::new();
        let mut rows = self.branches.iter().peekable();
        while let Some(((line, _), _)) = rows.peek() {
            let line = *line;
            let mut taken = Vec::new();
            while let Some((_, hits)) = rows.next_if(|((at, _), _)| *at == line) {
                taken.push(*hits > 0);
            }
            if self.lines.get(&line) == Some(&0) {
                continue;
            }
            let missed = taken.iter().enumerate().filter(|(_, is_taken)| !**is_taken);
            gaps.extend(missed.map(|(at, _)| CoverageGap {
                line,
                end_line: line,
                kind: GapKind::Branch,
                detail: format!(
                    "branch {} of {}: {}",
                    at.saturating_add(1),
                    taken.len(),
                    source_line(source, line)
                ),
            }));
        }
        gaps
    }

    fn file(&self, path: String, source: &[String]) -> FileCoverage {
        let count = |total: usize| u64::try_from(total).unwrap_or(u64::MAX);
        let lines = self.lines.iter().map(|(line, hits)| (*line, *hits > 0));
        let mut gaps = line_gaps(lines, source);
        gaps.extend(self.branch_gaps(source));
        gaps.sort_by_key(|gap| (gap.line, gap.kind != GapKind::Line));
        FileCoverage {
            path,
            covered: count(self.lines.values().filter(|hits| **hits > 0).count()),
            total: count(self.lines.len()),
            branches_covered: count(self.branches.values().filter(|hits| **hits > 0).count()),
            branches_total: count(self.branches.len()),
            gaps,
        }
    }
}

/// Each run of measured lines that never ran, as one gap. `lines` has each measured line in
/// order, and whether it ran.
#[must_use]
pub fn line_gaps(
    lines: impl IntoIterator<Item = (u32, bool)>,
    source: &[String],
) -> Vec<CoverageGap> {
    let mut gaps: Vec<CoverageGap> = Vec::new();
    let mut is_open = false;
    for (line, has_run) in lines {
        match gaps.last_mut() {
            _ if has_run => {}
            Some(gap) if is_open => gap.end_line = line,
            _ => gaps.push(CoverageGap {
                line,
                end_line: line,
                kind: GapKind::Line,
                detail: source_line(source, line),
            }),
        }
        is_open = !has_run;
    }
    gaps
}

/// The lines of a measured file, or none when it cannot be read.
#[must_use]
pub fn source(path: &Path) -> Vec<String> {
    crate::fs::read_to_string(path)
        .map(|text| text.lines().map(str::to_owned).collect())
        .unwrap_or_default()
}

/// The text of a 1-based line, short and without its indent, or an empty string.
#[must_use]
pub fn source_line(source: &[String], line: u32) -> String {
    let at = usize::try_from(line).ok().and_then(|at| at.checked_sub(1));
    let text = at.and_then(|at| source.get(at)).map_or("", |it| it.trim());
    if text.chars().nth(DETAIL_LIMIT).is_none() {
        return text.to_owned();
    }
    let kept = text.chars().take(DETAIL_LIMIT.saturating_sub(3));
    format!("{}...", kept.collect::<String>())
}

/// Read an lcov report of a run in `root`. The result has the files inside `root` for which
/// `is_measured` is true. It gets the path from `root` with `/`.
#[must_use]
pub fn lcov(
    report: &str,
    root: &Path,
    language: &str,
    is_measured: impl Fn(&str) -> bool,
) -> CoverageResult {
    let real = |path: &Path| crate::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
    let base = real(root);
    let mut files: BTreeMap<PathBuf, Points> = BTreeMap::new();
    let mut current: Option<&mut Points> = None;
    for row in report.lines().map(str::trim_end) {
        if let Some(path) = row.strip_prefix("SF:") {
            current = Some(files.entry(real(&base.join(path))).or_default());
        } else if row == "end_of_record" {
            current = None;
        } else if let Some(points) = &mut current {
            points.read(row);
        }
    }
    let files = files.into_iter().filter_map(|(path, points)| {
        let inside = path.strip_prefix(&base).ok()?;
        if inside.components().any(|part| part == Component::ParentDir) {
            return None;
        }
        let name = inside.to_string_lossy().replace('\\', "/");
        is_measured(&name).then(|| points.file(name, &source(&path)))
    });
    CoverageResult::of(language, "lines", files.collect(), String::new())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_report_gives_counts_and_the_places_that_never_ran() {
        let root = std::env::temp_dir().join(format!("vis-lang-lcov-{}", std::process::id()));
        std::fs::create_dir_all(root.join("src")).unwrap();
        let text = "one\n  if two {\nthree\nfour\n\nsix\nseven\n";
        std::fs::write(root.join("src/a.js"), text).unwrap();
        let place = root.join("src/a.js");
        let report = format!(
            "TN:\nSF:src/a.js\nFNF:1\nDA:1,1\nDA:2,4\nDA:3,0\nDA:4,0,checksum\nDA:6,0\nDA:7,0\n\
             BRDA:2,0,0,4\nBRDA:2,0,1,-\nBRDA:3,1,0,0\nLF:6\nend_of_record\r\n\
             SF:{}\nDA:7,2\nend_of_record\n\
             SF:src/a.test.js\nDA:1,1\nend_of_record\n\
             SF:../outside.js\nDA:1,0\nend_of_record\n",
            place.display()
        );
        let found = lcov(&report, &root, "javascript", |path| {
            !path.contains(".test.")
        });
        std::fs::remove_dir_all(&root).unwrap();
        assert_eq!(found.files.len(), 1);
        let file = &found.files[0];
        assert_eq!(
            (file.path.as_str(), found.unit.as_str()),
            ("src/a.js", "lines")
        );
        assert_eq!((found.covered, found.total), (3, 6));
        assert_eq!((found.branches_covered, found.branches_total), (1, 3));
        let gaps = file.gaps.iter();
        let gaps: Vec<_> = gaps
            .map(|gap| (gap.line, gap.end_line, gap.detail.as_str()))
            .collect();
        // Line 5 is not measured, so it does not end the gap. The branch of line 3 is in it.
        assert_eq!(gaps, [(2, 2, "branch 2 of 2: if two {"), (3, 6, "three")]);
    }

    #[test]
    fn a_long_line_is_cut() {
        let source = ["x".repeat(200)];
        assert_eq!(source_line(&source, 1).len(), 100);
        assert_eq!(source_line(&source, 0), "");
        assert_eq!(source_line(&source, 9), "");
    }
}
