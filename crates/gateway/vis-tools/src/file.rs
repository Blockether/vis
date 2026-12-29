use crate::{Access, Caller, Error, Files, Policy, Replay, Window, page_count};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    fmt::{NumBuffer, Write},
};
use vis_contract::{
    activity::{DiffLine, DiffLineKind, Evidence},
    foreign,
    runtime::{FileErrorKind, PageReplyNextOffset},
};

pub const MAX_TEXT_BYTES: usize = 16 * 1024 * 1024;

/// Display spelling does not resolve links or `..`.
pub fn spelling(path: &str) -> String {
    if !path.is_empty()
        && path != "."
        && !path.ends_with('/')
        && !path.starts_with("./")
        && !path.ends_with("/.")
        && !path.contains("//")
        && !path.contains("/./")
    {
        return path.to_owned();
    }
    let prefix = if path.starts_with("//") && !path.starts_with("///") {
        "//"
    } else if path.starts_with('/') {
        "/"
    } else {
        ""
    };
    let parts: Vec<_> = path
        .split('/')
        .filter(|p| !matches!(*p, "" | "."))
        .collect();
    if prefix.is_empty() && parts.is_empty() {
        ".".into()
    } else {
        format!("{prefix}{}", parts.join("/"))
    }
}

fn decode<'a>(display: &str, bytes: &'a [u8]) -> Result<&'a str, Error> {
    if bytes.len() > MAX_TEXT_BYTES {
        return Err(Error::file(
            FileErrorKind::ValueError,
            format!("{display}: file is larger than {MAX_TEXT_BYTES} bytes."),
        ));
    }
    std::str::from_utf8(bytes).map_err(|e| {
        Error::file(
            FileErrorKind::ValueError,
            format!("{display}: not UTF-8 at byte {}", e.valid_up_to()),
        )
    })
}

pub(crate) use vis_guest::runtime::file_text::lines;

fn path_arg(path: &Value) -> Result<&str, Error> {
    path.as_str()
        .ok_or_else(|| Error::file(FileErrorKind::TypeError, "Give a file path string."))
}

/// The options of `show`. A null is not the same as no option.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
struct ShowOptions<'a> {
    #[serde(
        deserialize_with = "foreign::given",
        skip_serializing_if = "Option::is_none"
    )]
    start: Option<Value>,
    #[serde(
        deserialize_with = "foreign::given",
        skip_serializing_if = "Option::is_none"
    )]
    end: Option<Value>,
    #[serde(
        deserialize_with = "foreign::given",
        skip_serializing_if = "Option::is_none"
    )]
    limit: Option<Value>,
    #[serde(
        deserialize_with = "foreign::given",
        skip_serializing_if = "Option::is_none"
    )]
    max_pages: Option<Value>,
    /// The name of the file in the text.
    #[serde(
        borrow,
        deserialize_with = "foreign::word",
        skip_serializing_if = "Option::is_none"
    )]
    display: Option<Cow<'a, str>>,
}

/// About the size of the break, the number and the mark before a line.
const LINE_MARK_BYTES: usize = 12;

/// Add a line of a file with its number. A page can have thousands, so this does not go
/// through a format.
pub(crate) fn number_line(text: &mut String, number: usize, row: &str) {
    text.push('\n');
    text.push_str(number.format_into(&mut NumBuffer::new()));
    text.push_str("│ ");
    text.push_str(row);
}

pub(crate) fn show(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    replay: &Replay,
) -> Result<Window, Error> {
    let positional = &replay.args;
    let options = replay.options_after(if positional.get(1).is_some_and(Value::is_object) {
        1
    } else {
        3
    });
    let options: ShowOptions<'_> = foreign::view(&options);
    let start_raw = options.start.unwrap_or_else(|| {
        positional
            .get(1)
            .filter(|v| !v.is_object())
            .cloned()
            .unwrap_or(json!(1))
    });
    let end_raw = options.end.unwrap_or_else(|| replay.arg(2).clone());
    let limit_raw = options.limit.unwrap_or(json!(250));
    let invalid = |field: &str| {
        Error::file(
            FileErrorKind::ValueError,
            format!("show: {field} must be a positive integer"),
        )
    };
    let start = crate::integer(&start_raw)
        .filter(|s| *s != "0")
        .ok_or_else(|| invalid("start"))?;
    let limit = crate::integer(&limit_raw)
        .filter(|s| *s != "0")
        .ok_or_else(|| invalid("limit"))?;
    let end = if end_raw.is_null() {
        None
    } else {
        Some(
            crate::integer(&end_raw)
                .filter(|s| *s != "0")
                .ok_or_else(|| invalid("end"))?,
        )
    };
    let count = page_count(options.max_pages.as_ref())?;
    if end
        .as_ref()
        .is_some_and(|end| (end.len(), end) < (start.len(), &start))
    {
        return Err(Error::file(
            FileErrorKind::ValueError,
            "show: end must not be less than start",
        ));
    }
    let path = spelling(path_arg(replay.arg(0))?);
    let permit = tools.policy.path(caller, Access::Read, &path)?;
    let is_window = options.max_pages.is_some();
    let display = tools.path_label(options.display.as_deref().unwrap_or(&permit.display));
    let bytes = tools.files.read(caller, &permit, MAX_TEXT_BYTES)?;
    let text = decode(&display, &bytes)?;
    let bound = |s: &str| s.parse::<usize>().unwrap_or(usize::MAX);
    let start = bound(&start);
    let end = end.as_deref().map(bound);
    let stop = end.unwrap_or_else(|| {
        if is_window && count.is_none() {
            usize::MAX
        } else {
            start
                .saturating_sub(1)
                .saturating_add(bound(&limit).saturating_mul(count.unwrap_or(1)))
        }
    });
    let mut rows = lines(text);
    let before = rows
        .by_ref()
        .take(stop.min(start.saturating_sub(1)))
        .count();
    let shown = rows.by_ref().take(stop.saturating_sub(before));
    let shown: Vec<_> = shown.map(|(_, row)| row).collect();
    let rest = rows.next().and_then(|(offset, _)| text.get(offset..));
    let rest = rest.map_or(0, vis_guest::runtime::file_text::line_count);
    let last = before.saturating_add(shown.len());
    let total = last.saturating_add(rest);
    let region = if shown.is_empty() {
        "0 lines".into()
    } else {
        format!("{start}-{last}")
    };
    // A long page can have a megabyte, so the text gets its block at once.
    let bytes: usize = shown.iter().map(|row| row.len() + LINE_MARK_BYTES).sum();
    let mut text = String::with_capacity(bytes.saturating_add(256));
    let _ = write!(text, "{display}  {region} of {total}");
    for (row, number) in shown.into_iter().zip(start..) {
        number_line(&mut text, number, row);
    }
    let cursor = (end.is_none() && last < total).then(|| last.saturating_add(1));
    let footer = cursor.map(|next| format!("… more lines remain; next starts at {next}."));
    let kept = json!(ShowOptions {
        limit: Some(limit_raw),
        display: options.display,
        ..ShowOptions::default()
    });
    let request = |start, end| {
        Replay::new(
            "show",
            vec![replay.arg(0).clone(), start, end, kept.clone()],
            Map::new(),
        )
    };
    if let Some(search) = tools.search {
        search.accessed(&permit.path);
    }
    if is_window {
        if let Some(footer) = footer {
            text.push('\n');
            text.push_str(&footer);
        }
        return Ok(Window::text(text));
    }
    Ok(Window::Page(Box::new(crate::Page {
        text,
        cursor: cursor.map(|at| PageReplyNextOffset::Number(crate::shell::wide(at))),
        next: cursor.map(|next| request(json!(next), Value::Null)),
        all: request(start_raw, end_raw),
        data: footer
            .map(|footer| ("footer".to_owned(), footer.into()))
            .into_iter()
            .collect(),
    })))
}

/// The options of `edit`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct EditOptions {
    #[serde(deserialize_with = "foreign::given")]
    verbose: Option<Value>,
}

/// Write the new text. Gives the preview that a runtime prints.
pub(crate) fn edit(
    files: &dyn Files,
    policy: &dyn Policy,
    caller: &Caller,
    args: &Replay,
) -> Result<(String, Option<Evidence>), Error> {
    let old = args.arg(1);
    let new = args.arg(2);
    let single;
    let changes = if new.is_null() {
        old.as_array()
            .filter(|pairs| !pairs.is_empty())
            .ok_or_else(|| {
                Error::file(
                    FileErrorKind::TypeError,
                    "edit: supply old and new text or a list of (old, new) pairs",
                )
            })?
    } else {
        single = vec![json!([old, new])];
        &single
    };
    let EditOptions { verbose } = foreign::view(&args.options);
    let verbose = match verbose.as_ref().unwrap_or_else(|| args.arg(3)) {
        Value::Null => false,
        Value::Bool(v) => *v,
        Value::String(_) | Value::Array(_) | Value::Object(_) | Value::Number(_) => {
            return Err(Error::file(
                FileErrorKind::TypeError,
                "edit: verbose must be boolean",
            ));
        }
    };
    let requested = path_arg(args.arg(0))?;
    let path = spelling(requested);
    let permit = policy.path(caller, Access::Write, &path)?;
    let file = files.open_edit(caller, &permit, MAX_TEXT_BYTES)?;
    let before = decode(&permit.display, file.bytes())?;
    let edited = vis_guest::runtime::file_text::edit_text(before, changes)
        .map_err(|error| Error::file(error.kind, error.message))?;
    let after = edited.text;
    let (preview, evidence) = edit_preview(requested, before, &after, edited.first_change, verbose);
    if after != before {
        let current = policy.path(caller, Access::Write, &path)?;
        if current.path != permit.path {
            return Err(Error::changed(&permit.display));
        }
        file.commit(policy, caller, &current, after.as_bytes())?;
    }
    Ok((preview, evidence))
}

const ACTIVITY_CHANGES: usize = 6;
const ACTIVITY_COLUMNS: usize = 120;

fn diffstat(path: &str, added: usize, removed: usize) -> String {
    let total = added.saturating_add(removed);
    // Scale large bars but keep both signs visible for mixed changes.
    let scale = |count: usize| count.saturating_mul(40).div_ceil(total.max(40));
    let plus = "+".repeat(scale(added));
    let minus = "-".repeat(scale(removed));
    format!("{path} | {total} {plus}{minus}")
}

// A single replacement with distinct neighbours has no alignment choices.
// Keep Myers for insertions, deletions and ambiguous runs of equal lines.
fn line_preview(
    path: &str,
    before: &str,
    after: &str,
    first_change: usize,
) -> Option<(String, Evidence)> {
    use similar::{DiffOp, udiff::UnifiedHunkHeader};

    let prefix = before.get(..first_change)?;
    let start = prefix.rfind('\n').map_or(0, |i| i + 1);
    let mut old = before.get(start..)?.split_inclusive('\n');
    let mut new = after.get(start..)?.split_inclusive('\n');
    let (removed, added) = (old.next()?, new.next()?);
    let tail = before.get(start + removed.len()..)?;
    if tail != after.get(start + added.len()..)? || before.contains('\r') || added.contains('\r') {
        return None;
    }
    let head = before.get(..start)?;
    let previous = head.split_inclusive('\n').next_back();
    let next = old.clone().next();
    if [previous, next]
        .into_iter()
        .flatten()
        .any(|row| row == removed || row == added)
    {
        return None;
    }
    let index = vis_guest::runtime::file_text::line_count(head);
    let first = index.saturating_sub(3);
    let len = index - first + 1 + old.take(3).count();
    let header = UnifiedHunkHeader::new(&[DiffOp::Replace {
        old_index: first,
        old_len: len,
        new_index: first,
        new_len: len,
    }])
    .to_string();
    let text = format!("{}\n{header}", diffstat(path, 1, 1));
    let mut truncated = false;
    let lines = vec![
        DiffLine::new(DiffLineKind::Hunk, header),
        activity_line(DiffLineKind::Deletion, removed, &mut truncated),
        activity_line(DiffLineKind::Addition, added, &mut truncated),
    ];
    Some((text, activity_diff(path, lines, 1, 1, truncated)))
}

fn edit_preview(
    path: &str,
    before: &str,
    after: &str,
    first_change: usize,
    verbose: bool,
) -> (String, Option<Evidence>) {
    use std::time::{Duration, Instant};
    if before == after {
        return ("No changes.".into(), None);
    }
    if !verbose && let Some((text, activity)) = line_preview(path, before, after, first_change) {
        return (text, Some(activity));
    }
    let old = vis_guest::runtime::file_text::diff_lines(before);
    let new = vis_guest::runtime::file_text::diff_lines(after);
    let timeout = Duration::from_millis(250);
    if verbose {
        let diff = similar::TextDiff::configure()
            .newline_terminated(true)
            .timeout(timeout)
            .diff_slices(&old, &new);
        return render_preview(
            path,
            &old,
            &new,
            diff.ops().to_vec(),
            Some(unified(path, &diff)),
        );
    }
    // TextDiff hashes every line of a long file. Myers can compare the
    // slices directly and skip unchanged runs around small edits.
    let ops = similar::capture_diff_slices_deadline(
        similar::Algorithm::Myers,
        &old,
        &new,
        Instant::now().checked_add(timeout),
    );
    render_preview(path, &old, &new, ops, None)
}

fn unified<'a>(path: &str, diff: &'a similar::TextDiff<'a, 'a, 'a, str>) -> String {
    let name = path
        .strip_prefix("./")
        .unwrap_or(path)
        .trim_start_matches('/');
    diff.unified_diff()
        .context_radius(3)
        .header(&format!("a/{name}"), &format!("b/{name}"))
        .to_string()
}

fn render_preview(
    path: &str,
    old: &[&str],
    new: &[&str],
    ops: Vec<similar::DiffOp>,
    full: Option<String>,
) -> (String, Option<Evidence>) {
    use similar::{ChangeTag, DiffTag, udiff::UnifiedHunkHeader};
    let mut added = 0usize;
    let mut removed = 0usize;
    for op in ops.iter().filter(|op| op.tag() != DiffTag::Equal) {
        added = added.saturating_add(op.new_range().len());
        removed = removed.saturating_add(op.old_range().len());
    }
    let summary = full.is_none();
    let mut text = full.unwrap_or_else(|| diffstat(path, added, removed));
    let mut lines = Vec::new();
    let mut shown = 0usize;
    let mut truncated = false;
    for (index, hunk) in similar::group_diff_ops(ops, 3)
        .iter()
        .filter(|h| !h.is_empty())
        .enumerate()
    {
        if summary && index == 50 {
            text.push_str("\n… more hunks.");
            break;
        }
        let header = UnifiedHunkHeader::new(hunk).to_string();
        if summary {
            text.push('\n');
            text.push_str(&header);
        }
        if shown == ACTIVITY_CHANGES {
            continue;
        }
        lines.push(DiffLine::new(DiffLineKind::Hunk, header));
        for change in hunk.iter().flat_map(|op| op.iter_changes(old, new)) {
            let kind = match change.tag() {
                ChangeTag::Equal => continue,
                ChangeTag::Insert => DiffLineKind::Addition,
                ChangeTag::Delete => DiffLineKind::Deletion,
            };
            lines.push(activity_line(kind, change.value(), &mut truncated));
            shown = shown.saturating_add(1);
            if shown == ACTIVITY_CHANGES {
                break;
            }
        }
        if !summary && shown == ACTIVITY_CHANGES {
            break;
        }
    }
    let activity = activity_diff(
        path,
        lines,
        added,
        removed,
        truncated || shown < added.saturating_add(removed),
    );
    (text, Some(activity))
}

fn activity_line(kind: DiffLineKind, text: &str, truncated: &mut bool) -> DiffLine {
    let text = text.trim_end_matches(['\r', '\n']);
    let mut line: String = text.chars().take(ACTIVITY_COLUMNS).collect();
    if line.len() < text.len() {
        line.push('…');
        *truncated = true;
    }
    DiffLine::new(kind, line)
}

fn activity_diff(
    path: &str,
    lines: Vec<DiffLine>,
    added: usize,
    removed: usize,
    is_truncated: bool,
) -> Evidence {
    let count = |lines: usize| u64::try_from(lines).unwrap_or(u64::MAX);
    Evidence::Diff {
        text: path.into(),
        lines,
        additions: count(added),
        deletions: count(removed),
        modifications: 0,
        is_truncated,
        is_redacted: false,
    }
}

#[test]
fn edit_preview_matches_the_full_diff_across_line_endings_and_context_boundaries() {
    let wide = "é".repeat(ACTIVITY_COLUMNS + 1);
    for size in [1, 2, 6, 8, 151] {
        for index in 0..size {
            let mut rows = vec!["same\n"; size];
            rows[index] = "old\r\n";
            let before = rows.concat();
            for new in [
                "new\r\n",
                "same\n",
                "different\r",
                "one\ntwo\n",
                "last without newline",
                &wide,
                "",
            ] {
                rows[index] = new;
                let after = rows.concat();
                let full = similar::TextDiff::from_lines(&before, &after);
                for verbose in [false, true] {
                    assert_eq!(
                        edit_preview("src", &before, &after, index * "same\n".len(), verbose),
                        render_preview(
                            "src",
                            full.old_slices(),
                            full.new_slices(),
                            full.ops().to_vec(),
                            verbose.then(|| unified("src", &full))
                        )
                    );
                }
            }
        }
    }
}

#[test]
fn edit_preview_bounds_activity_and_summary_for_many_hunks() {
    let before = (0..540).map(|i| format!("line {i}\n")).collect::<String>();
    let after = before.replace("line 0\n", "changed\n");
    let after = after.replace("0\n", "x\n");
    let (summary, activity) = edit_preview("file", &before, &after, 0, false);
    let (full, verbose_activity) = edit_preview("file", &before, &after, 0, true);
    assert_eq!(activity, verbose_activity);
    assert_eq!(summary.matches("\n@@").count(), 50);
    assert!(summary.ends_with("… more hunks."));
    assert_eq!(full.matches("\n@@").count(), 54);
    assert!(full.contains("+line 53x"));
}

#[test]
fn edit_preview_matches_myers_for_local_replacements_and_shifted_lines() {
    for size in [1, 2, 4, 7, 10, 153] {
        let rows: Vec<_> = (0..size).map(|i| format!("row {i} λ\n")).collect();
        let before = rows.concat();
        for index in 0..size {
            let at = rows[..index].concat().len();
            let start = at + "row ".len();
            let mut changed = before.clone();
            changed.replace_range(start..at + rows[index].len() - 1, "changed 🦀");
            let (summary, activity) = line_preview("src", &before, &changed, start).unwrap();
            let expected = edit_preview("src", &before, &changed, start, true);
            assert_eq!(Some(activity), expected.1);
            let header = expected.0.lines().nth(2).unwrap();
            assert_eq!(summary, format!("src | 2 +-\n{header}"));
        }
    }
    for (before, after, at) in [
        ("a\nb\nc\n", "a\na\nc\n", 2),
        ("a\nb\nc\n", "a\nc\nc\n", 2),
        ("a\nb\nc\n", "a\nc\n", 2),
        ("a\nb\r\n", "a\nb\n", 3),
        ("a\nb\n", "a\nb", 3),
        ("a\nb", "a\n", 2),
        ("a\nb\nc\n", "a\nb\nx\nc\n", 4),
        ("a\nold", "a\nnew", 2),
        ("a\n💡\nx", "a\n💡\ny", "a\n💡\n".len()),
    ] {
        let full = similar::TextDiff::from_lines(before, after);
        assert_eq!(
            edit_preview("src", before, after, at, false),
            render_preview(
                "src",
                full.old_slices(),
                full.new_slices(),
                full.ops().to_vec(),
                None
            )
        );
    }
}
