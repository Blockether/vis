//! coverage.py's JSON report as contract coverage.
//!
//! The report gives each file's covered lines and branches, and the gaps: the
//! lines and the branches that never ran. Test modules are left out, and files
//! come back least covered first.

use std::{
    cell::RefCell,
    collections::{BTreeMap, VecDeque},
    hash::{BuildHasher, RandomState},
    path::{Path, PathBuf},
};
use vis_extension::{CallContext, Error};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use serde_json::Value;
use vis_lang::json::{or_default, rows};
use vis_lang::{CoverageGap, CoverageResult, FileCoverage};

// Only the extension can read its scratch. Keep the original JSON in this worker,
// never accept a path from another tool or expose one to the session.
const LIMIT: usize = 32 * 1024 * 1024;
struct Report {
    owner: String,
    handle: String,
    json: String,
}

thread_local! {
    static REPORTS: RefCell<VecDeque<Report>> = const { RefCell::new(VecDeque::new()) };
}

async fn owner(cx: &CallContext) -> Result<String, Error> {
    #[derive(Deserialize)]
    struct Caller {
        session_id: Option<String>,
    }
    let caller: Caller = cx.host_call("caller", ()).await?;
    caller
        .session_id
        .filter(|id| !id.is_empty())
        .ok_or_else(|| crate::errors::failed("No coverage session"))
}

pub(crate) async fn save(cx: &CallContext, json: String) -> Result<String, Error> {
    if json.len() > LIMIT {
        return Ok(String::new());
    }
    let owner = owner(cx).await?;
    let handle = format!("{:016x}", RandomState::new().hash_one(&owner));
    REPORTS.with_borrow_mut(|reports| {
        let mut size = json.len() + reports.iter().map(|r| r.json.len()).sum::<usize>();
        while reports.len() >= 16 || size > LIMIT {
            let Some(oldest) = reports.pop_front() else {
                break;
            };
            size -= oldest.json.len();
        }
        reports.push_back(Report {
            owner,
            handle: handle.clone(),
            json,
        });
    });
    Ok(handle)
}

pub(crate) async fn read(cx: &CallContext, handle: &str) -> Result<Value, Error> {
    let owner = owner(cx).await?;
    REPORTS.with_borrow(|reports| {
        reports
            .iter()
            .find(|r| r.owner == owner && r.handle == handle)
            .and_then(|r| serde_json::from_str(&r.json).ok())
            .ok_or_else(|| {
                crate::errors::failed("Unknown or expired coverage report in this session")
            })
    })
}

/// The temporary report inside a single run.
pub const REPORT: &str = "coverage.json";
/// How much of a line's text a gap keeps.
pub const DETAIL_LIMIT: usize = 100;

/// The JSON report of coverage.py. Only the keys that the tool reads.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Measured {
    #[serde(deserialize_with = "or_default")]
    files: BTreeMap<String, MeasuredFile>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct MeasuredFile {
    #[serde(deserialize_with = "rows")]
    executed_lines: Vec<i64>,
    #[serde(deserialize_with = "rows")]
    missing_lines: Vec<i64>,
    /// From one line to another. A negative target leaves the function.
    #[serde(deserialize_with = "rows")]
    missing_branches: Vec<(i64, i64)>,
    #[serde(deserialize_with = "or_default")]
    summary: Summary,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct Summary {
    #[serde(deserialize_with = "or_default")]
    covered_lines: u64,
    #[serde(deserialize_with = "or_default")]
    num_statements: u64,
    #[serde(deserialize_with = "or_default")]
    covered_branches: u64,
    #[serde(deserialize_with = "or_default")]
    num_branches: u64,
}

/// Whether `path` is a test module, which coverage results leave out.
#[must_use]
pub fn is_test_file(path: &str) -> bool {
    let normalized = path.replace('\\', "/");
    let parts: Vec<&str> = normalized.split('/').collect();
    let name = parts.last().copied().unwrap_or_default();
    name == "conftest.py"
        || name.starts_with("test_")
        || name.ends_with("_test.py")
        || parts
            .iter()
            .rev()
            .skip(1)
            .any(|part| *part == "test" || *part == "tests")
}

/// The lines of a measured file, or none when it cannot be read.
#[must_use]
pub fn source(root: &Path, path: &str) -> Vec<String> {
    vis_lang::fs::read_to_string(root.join(path))
        .map(|text| text.lines().map(str::to_owned).collect())
        .unwrap_or_default()
}

/// Line `line` of a file, stripped and clipped, or an empty string.
#[must_use]
pub fn text(lines: &[String], line: usize) -> String {
    let found = line
        .checked_sub(1)
        .and_then(|at| lines.get(at))
        .map_or("", |found| found.trim());
    crate::errors::clip(found, DETAIL_LIMIT)
}

/// Each run of statements that never ran, as one gap.
fn line_gaps(info: &MeasuredFile, lines: &[String]) -> Vec<CoverageGap> {
    let missing = &info.missing_lines;
    let mut statements = info.executed_lines.clone();
    statements.extend(missing);
    statements.sort_unstable();
    statements.dedup();
    let mut gaps = Vec::new();
    let mut current: Vec<i64> = Vec::new();
    for line in statements.into_iter().chain(std::iter::once(-1)) {
        if missing.contains(&line) {
            current.push(line);
            continue;
        }
        if let (Some(first), Some(last)) = (current.first(), current.last()) {
            let start = usize::try_from(*first).unwrap_or(0);
            gaps.push(CoverageGap {
                line: u32::try_from(*first).unwrap_or(0),
                end_line: u32::try_from(*last).unwrap_or(0),
                kind: "line".into(),
                detail: text(lines, start),
            });
            current.clear();
        }
    }
    gaps
}

/// Each branch that never ran from a line that did, as `12 -> 14: source`.
fn branch_gaps(info: &MeasuredFile, lines: &[String]) -> Vec<CoverageGap> {
    let branches = info.missing_branches.iter();
    branches
        .filter(|(start, _)| !info.missing_lines.contains(start))
        .map(|&(start, end)| {
            let target = if end < 0 {
                "exit".to_owned()
            } else {
                end.to_string()
            };
            CoverageGap {
                line: u32::try_from(start).unwrap_or(0),
                end_line: u32::try_from(start).unwrap_or(0),
                kind: "branch".into(),
                detail: format!(
                    "{start} -> {target}: {}",
                    text(lines, usize::try_from(start).unwrap_or(0))
                ),
            }
        })
        .collect()
}

/// The path a file is reported under: relative to the project when inside it.
fn name_of(path: &str, root: &Path) -> String {
    let named = PathBuf::from(path);
    if named.has_root() {
        let resolved = root.real().unwrap_or_else(|_| root.to_path_buf());
        if let Ok(rest) = named
            .strip_prefix(root)
            .or_else(|_| named.strip_prefix(&resolved))
        {
            return rest.to_string_lossy().replace('\\', "/");
        }
        return path.to_owned();
    }
    Path::new(path).to_string_lossy().replace('\\', "/")
}

/// A coverage.py JSON report as a `CoverageResult`, without test modules.
#[must_use]
pub fn of(data: &Measured, root: &Path, report: &str) -> CoverageResult {
    let mut files = Vec::new();
    for (path, info) in &data.files {
        let name = name_of(path, root);
        if is_test_file(&name) {
            continue;
        }
        let lines = source(root, path);
        let mut gaps = line_gaps(info, &lines);
        gaps.extend(branch_gaps(info, &lines));
        gaps.sort_by_key(|gap| (gap.line, gap.kind != "line"));
        files.push(FileCoverage {
            path: name,
            covered: info.summary.covered_lines,
            total: info.summary.num_statements,
            branches_covered: info.summary.covered_branches,
            branches_total: info.summary.num_branches,
            gaps,
        });
    }
    files.sort_by(|left, right| {
        let share = |file: &FileCoverage| {
            if file.total == 0 {
                1.0
            } else {
                file.covered as f64 / file.total as f64
            }
        };
        share(left)
            .partial_cmp(&share(right))
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| left.path.cmp(&right.path))
    });
    let covered = files.iter().map(|file| file.covered).sum();
    let total = files.iter().map(|file| file.total).sum();
    let branches_covered = files.iter().map(|file| file.branches_covered).sum();
    let branches_total = files.iter().map(|file| file.branches_total).sum();
    CoverageResult {
        language: "python".into(),
        unit: "lines".into(),
        covered,
        total,
        files,
        report: report.to_owned(),
        branches_covered,
        branches_total,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const DATA: &str = r#"{
      "files": {
        "/p/src/app.py": {
          "executed_lines": [1, 4, 5, 8],
          "missing_lines": [2, 3, 9],
          "missing_branches": [[8, 9], [8, -1]],
          "summary": {"covered_lines": 4, "num_statements": 7,
                      "covered_branches": 0, "num_branches": 2}
        },
        "/p/tests/test_app.py": {
          "executed_lines": [1], "missing_lines": [],
          "summary": {"covered_lines": 1, "num_statements": 1}
        }
      }
    }"#;

    #[test]
    fn modules_are_left_out_and_runs_of_missing_lines_become_one_gap() {
        let root = Path::new("/p");
        let data: Measured = serde_json::from_str(DATA).unwrap();
        let measured = of(&data, root, "");
        assert_eq!(measured.files.len(), 1);
        assert_eq!(measured.files[0].path, "src/app.py");
        assert_eq!((measured.covered, measured.total), (4, 7));
        assert_eq!((measured.branches_covered, measured.branches_total), (0, 2));
        let kinds: Vec<_> = measured.files[0]
            .gaps
            .iter()
            .map(|gap| (gap.line, gap.end_line, gap.kind.as_str()))
            .collect();
        assert_eq!(
            kinds,
            [
                (2, 3, "line"),
                (8, 8, "branch"),
                (8, 8, "branch"),
                (9, 9, "line")
            ]
        );
    }

    #[test]
    fn a_test_path_is_recognised_by_name_or_directory() {
        assert!(is_test_file("tests/helpers.py"));
        assert!(is_test_file("src/test_app.py"));
        assert!(is_test_file("src/app_test.py"));
        assert!(is_test_file("conftest.py"));
        assert!(!is_test_file("src/app.py"));
        assert!(!is_test_file("src/contest.py"));
    }

    #[test]
    fn files_come_back_least_covered_first() {
        let data: Measured = serde_json::from_str(
            r#"{
          "files": {
            "a.py": {"summary": {"covered_lines": 9, "num_statements": 10}},
            "b.py": {"summary": {"covered_lines": 1, "num_statements": 10}}
          }
        }"#,
        )
        .unwrap();
        let measured = of(&data, Path::new("/p"), "coverage.json");
        assert_eq!(measured.files[0].path, "b.py");
        assert_eq!(measured.report, "coverage.json");
    }
}
