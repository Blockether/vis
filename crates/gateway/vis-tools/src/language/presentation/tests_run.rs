use serde_json::{Value, json};
use vis_contract::language::{
    CoverageResult, FileCoverage, Freshness, GapKind, TestFailure, TestResult,
};

use super::{
    MAX_FINDINGS, MAX_ROWS, MAX_SECTIONS, basename, checks, clip, code, count, flat, line,
    location, put, section, table, tail, text,
};

fn test_counts(result: &TestResult) -> String {
    let counts = [
        (result.failed, "failed"),
        (result.passed, "passed"),
        (result.skipped, "skipped"),
    ];
    let said = counts
        .into_iter()
        .filter(|(n, _)| *n != 0)
        .map(|(n, label)| format!("{n} {label}"))
        .collect::<Vec<_>>()
        .join(", ");
    if said.is_empty() {
        "no tests ran".into()
    } else {
        said
    }
}

fn test_tally(result: &TestResult) -> Option<Value> {
    let counts = [
        (result.passed, "passed", "ok"),
        (result.failed, "failed", "error"),
        (result.skipped, "skipped", "idle"),
    ];
    let segments: Vec<_> = counts
        .into_iter()
        .filter(|(n, _, _)| *n != 0)
        .map(|(n, label, tone)| json!({"label": label, "count": n, "tone": tone}))
        .collect();
    if segments.is_empty() {
        return None;
    }
    let mut tally = json!({"type": "tally", "segments": segments});
    let sum: u128 = counts.into_iter().map(|(n, _, _)| u128::from(n)).sum();
    if u128::from(result.total) >= sum {
        put(&mut tally, "total", json!(result.total));
    }
    Some(tally)
}

fn leading_space(line: &str) -> &str {
    line.get(
        ..line
            .len()
            .saturating_sub(line.trim_start_matches([' ', '\t']).len()),
    )
    .unwrap_or_default()
}

fn dedent(text: &str) -> String {
    let margin = text
        .lines()
        .filter(|line| !line.trim_matches([' ', '\t']).is_empty())
        .map(leading_space)
        .reduce(|a, b| {
            let n = a.bytes().zip(b.bytes()).take_while(|(a, b)| a == b).count();
            a.get(..n).unwrap_or_default()
        })
        .unwrap_or_default();
    text.lines()
        .map(|line| {
            if line.trim_matches([' ', '\t']).is_empty() {
                ""
            } else {
                line.strip_prefix(margin).unwrap_or(line)
            }
        })
        .collect::<Vec<_>>()
        .join("\n")
}

fn value_label(line: &str, has_value: bool) -> Option<(String, &str)> {
    let (label, text) = line.trim().split_once(':')?;
    if ["expected", "actual", "received", "form", "diff"]
        .iter()
        .any(|label_| label.eq_ignore_ascii_case(label_))
    {
        return Some((
            label.to_ascii_lowercase(),
            text.trim_start_matches([' ', '\t']),
        ));
    }
    let mut label_bytes = label.bytes();
    if has_value
        && text.is_empty()
        && (2..=41).contains(&label.len())
        && label_bytes.next().is_some_and(|b| b.is_ascii_uppercase())
        && label_bytes.all(|b| b.is_ascii_alphabetic() || b == b' ')
    {
        return Some((label.to_ascii_lowercase(), ""));
    }
    None
}

fn values(message: &str) -> (String, Vec<(String, String)>) {
    let mut before = Vec::new();
    let mut values: Vec<(String, Vec<&str>)> = Vec::new();
    for line in message.lines() {
        match (value_label(line, !values.is_empty()), values.last_mut()) {
            (Some((label, value)), _) => values.push((label, vec![value])),
            (None, Some((_, lines))) => lines.push(line),
            (None, None) => before.push(line),
        }
    }
    let values = values
        .into_iter()
        .filter_map(|(label, lines)| {
            let value = dedent(&lines.join("\n"));
            let value = value.trim_matches('\n').trim_end();
            (!value.is_empty()).then(|| (label, value.into()))
        })
        .collect();
    (before.join("\n").trim().into(), values)
}

fn capitalized(label: &str) -> String {
    let mut chars = label.chars();
    chars
        .next()
        .into_iter()
        .flat_map(char::to_uppercase)
        .chain(chars)
        .collect()
}

fn failure_details(message: &str, language: Option<&str>) -> (String, Vec<Value>, bool) {
    let (before, values) = values(message);
    let (first, rest) = before.split_once('\n').unwrap_or((&before, ""));
    let (reason, detail) = if let Some((label, value)) = values
        .first()
        .filter(|_| first.trim().is_empty() || flat(first).chars().count() > 80)
    {
        let first = value.lines().next().unwrap_or_default();
        (format!("{}: {first}", capitalized(label)), before.as_str())
    } else {
        (first.to_owned(), rest)
    };
    let mut content = Vec::new();
    if !detail.trim().is_empty() {
        content.push(code(&dedent(detail), language));
    }
    let compared = !values.is_empty();
    if compared {
        let rows: Vec<_> = values
            .into_iter()
            .take(16)
            .map(|(label, value)| {
                let tone = match label.as_str() {
                    "expected" | "only in first argument" => "ok",
                    "actual" | "received" | "only in second argument" => "error",
                    _ => "idle",
                };
                let mut row = json!({"label": label, "text": clip(&value), "tone": tone});
                if let Some(language) = language {
                    put(&mut row, "language", json!(language));
                }
                row
            })
            .collect();
        content.push(json!({"type": "compare", "rows": rows}));
    }
    (reason, content, compared)
}

fn failure_section(failure: &TestFailure, language: Option<&str>) -> Value {
    let dedented = dedent(&failure.message);
    let message = dedented.trim();
    let (reason, mut content, compared) = failure_details(message, language);
    let whole = location(&failure.path, failure.line);
    let named = location(basename(&failure.path), failure.line);
    let said = [named.as_str(), reason.trim()]
        .into_iter()
        .filter(|s| !s.is_empty())
        .collect::<Vec<_>>()
        .join(" · ");
    let summary = line(&said, 200);
    if summary != flat(&said) && !compared {
        content = vec![code(message, language)];
    }
    if whole != named {
        content.insert(0, text(whole));
    }
    let parts: Vec<_> = failure
        .test
        .split(" › ")
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .collect();
    let trail: Vec<_> = parts
        .iter()
        .rev()
        .skip(1)
        .take(8)
        .rev()
        .map(|part| line(part, 128))
        .filter(|part| !part.is_empty())
        .collect();
    let name = if parts.len() > 1 {
        parts.last().copied().unwrap_or_default()
    } else {
        &failure.test
    };
    let mut headline = tail(name, 200);
    if headline.is_empty() {
        headline = line(&failure.path, 200);
    }
    if headline.is_empty() {
        headline = "Unnamed test".into();
    }
    let mut section = section(
        &headline,
        if summary.is_empty() {
            "no message"
        } else {
            &summary
        },
        content,
    );
    if !trail.is_empty() {
        put(&mut section, "trail", json!(trail));
    }
    section
}

fn coverage_summary(coverage: &CoverageResult) -> String {
    if coverage.total == 0 {
        return format!("no {} measured", coverage.unit);
    }
    let mut said = format!(
        "{:.1}% of {} {}",
        coverage.percent(),
        coverage.total,
        coverage.unit
    );
    if let Some(percent) = coverage.branch_percent() {
        let noun = if coverage.branches_total == 1 {
            "branch"
        } else {
            "branches"
        };
        said.push_str(&format!(
            ", {percent:.1}% of {} {noun}",
            coverage.branches_total
        ));
    }
    said
}

fn coverage_content(coverage: &CoverageResult, content: &mut Vec<Value>) {
    let branches = coverage.files.iter().any(|row| row.branches_total > 0);
    if !coverage.files.is_empty() {
        let unit = capitalized(&coverage.unit.to_lowercase());
        let mut columns = vec!["File", "Covered", &unit];
        if branches {
            columns.push("Branches");
        }
        let rows = coverage.files.iter().take(MAX_ROWS).map(|row| {
            let mut cells = vec![
                row.path.clone(),
                format!("{:.1}%", row.percent()),
                format!("{}/{}", row.covered, row.total),
            ];
            if branches {
                cells.push(format!("{}/{}", row.branches_covered, row.branches_total));
            }
            cells
        });
        content.push(table(&columns, rows));
        if coverage.files.len() > MAX_ROWS {
            content.push(text(format!(
                "Showing the {MAX_ROWS} least covered of {}.",
                count(coverage.files.len(), "file")
            )));
        }
    }
    if !coverage.report.is_empty() {
        content.push(text(format!("Report: {}", coverage.report)));
    }
}

fn gap_section(file: &FileCoverage) -> Value {
    let rows = file.gaps.iter().take(MAX_FINDINGS).map(|gap| {
        let at = if gap.end_line > gap.line {
            format!("{}-{}", gap.line, gap.end_line)
        } else if gap.line == 0 {
            String::new()
        } else {
            gap.line.to_string()
        };
        let kind = match gap.kind {
            GapKind::Line => "line",
            GapKind::Branch => "branch",
            GapKind::Expression => "expression",
        };
        vec![at, kind.into(), line(&gap.detail, 200)]
    });
    let mut content = vec![table(&["Line", "Kind", "Never ran"], rows)];
    if file.gaps.len() > MAX_FINDINGS {
        content.push(text(format!(
            "Showing the first {MAX_FINDINGS} of {} gaps.",
            file.gaps.len()
        )));
    }
    let summary = format!(
        "{} · {:.1}% covered",
        count(file.gaps.len(), "gap"),
        file.percent()
    );
    section(&file.path, &summary, content)
}

/// A failure with no path and no line is the runner failing, such as `vitest run`.
fn run_failure(result: &TestResult) -> Option<&TestFailure> {
    match result.failures.as_slice() {
        [failure] if failure.path.is_empty() && failure.line == 0 && result.passed == 0 => {
            Some(failure)
        }
        _ => None,
    }
}

pub fn test_presentation(label: &str, result: &TestResult) -> Value {
    let mut card = test_card(label, result);
    let note = match result.freshness {
        Freshness::Stable => return card,
        Freshness::Changed => "Checkout changed",
        Freshness::Unknown => "Checkout freshness unknown",
    };
    put(&mut card, "aside", json!(note));
    if result.is_passed
        && let Some(fields) = card.as_object_mut()
    {
        fields.remove("verdict");
    }
    card
}

fn test_card(label: &str, result: &TestResult) -> Value {
    // The run itself failed: its name joins the head line and its reason is the body.
    if let Some(failure) = run_failure(result) {
        let name = line(&failure.test, 128);
        let headline = if name.is_empty() {
            label.to_owned()
        } else {
            format!("{label} · {name}")
        };
        let mut content: Vec<_> = test_tally(result).into_iter().collect();
        let message = dedent(&failure.message);
        if !message.trim().is_empty() {
            content.push(code(message.trim(), None));
        }
        return checks(&headline, &test_counts(result), content, Vec::new(), false);
    }
    let mut summary = test_counts(result);
    let language = (!result.language.is_empty()
        && result.language.bytes().all(|b| b.is_ascii_lowercase())
        && result.language.len() <= 256)
        .then_some(result.language.as_str());
    let mut sections: Vec<_> = result
        .failures
        .iter()
        .take(MAX_SECTIONS)
        .map(|failure| failure_section(failure, language))
        .collect();
    let mut content: Vec<_> = test_tally(result).into_iter().collect();
    if result.failures.len() > MAX_SECTIONS {
        content.push(text(format!(
            "Showing the first {MAX_SECTIONS} of {} failing tests.",
            result.failures.len()
        )));
    } else if result.failures.is_empty() && !result.is_passed && !result.output.is_empty() {
        content.push(code(&result.output, None));
    }
    if let Some(coverage) = &result.coverage {
        summary.push_str(" · ");
        summary.push_str(&coverage_summary(coverage));
        coverage_content(coverage, &mut content);
        sections.extend(
            coverage
                .files
                .iter()
                .filter(|row| !row.gaps.is_empty())
                .take(MAX_ROWS)
                .map(gap_section),
        );
    }
    checks(label, &summary, content, sections, result.is_passed)
}
