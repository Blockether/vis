use crate::{Access, Caller, Error, Files, Policy, Replay, Window, page_count};
use serde_json::{Value, json};
use std::fmt::Write;

pub const MAX_TEXT_BYTES: usize = 16 * 1024 * 1024;

/// Display spelling does not resolve links or `..`.
pub fn spelling(path: &str) -> String {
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
            "ValueError",
            format!("{display}: file is larger than {MAX_TEXT_BYTES} bytes."),
        ));
    }
    std::str::from_utf8(bytes).map_err(|e| {
        Error::file(
            "ValueError",
            format!("{display}: not UTF-8 at byte {}", e.valid_up_to()),
        )
    })
}

pub(crate) use vis_guest::runtime::file_text::lines;

fn path_arg(path: &Value) -> Result<&str, Error> {
    path.as_str()
        .ok_or_else(|| Error::file("TypeError", "Give a file path string."))
}

pub(crate) fn show(
    tools: &crate::Tools<'_>,
    caller: &Caller,
    replay: &Replay,
) -> Result<Window, Error> {
    let positional = &replay.args;
    let mut options = replay.options_after(if positional.get(1).is_some_and(Value::is_object) {
        1
    } else {
        3
    });
    let start_raw = options.remove("start").unwrap_or_else(|| {
        positional
            .get(1)
            .filter(|v| !v.is_object())
            .cloned()
            .unwrap_or(json!(1))
    });
    let end_raw = options
        .remove("end")
        .unwrap_or_else(|| replay.arg(2).clone());
    let limit_raw = options.get("limit").cloned().unwrap_or(json!(250));
    let invalid = |field: &str| {
        Error::file(
            "ValueError",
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
    let count = page_count(options.get("max_pages"))?;
    if end
        .as_ref()
        .is_some_and(|end| (end.len(), end) < (start.len(), &start))
    {
        return Err(Error::file(
            "ValueError",
            "show: end must not be less than start",
        ));
    }
    let path = spelling(path_arg(replay.arg(0))?);
    let permit = tools.policy.path(caller, Access::Read, &path)?;
    let is_window = options.remove("max_pages").is_some();
    let display = options
        .get("display")
        .and_then(Value::as_str)
        .unwrap_or(&permit.display);
    let display = tools.path_label(display);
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
    let mut body = String::new();
    let mut total = 0;
    let mut rows = lines(text);
    for (_, row) in rows.by_ref().take(stop) {
        total += 1;
        if start <= total {
            let _ = write!(body, "\n{total}│ {row}");
        }
    }
    // Count the rest without splitting every line in an LF-only file.
    // The shared iterator also handles lone CR and mixed line endings.
    if total == stop {
        total = if text.contains('\r') {
            total + rows.count()
        } else {
            text.matches('\n').count() + usize::from(!text.is_empty() && !text.ends_with('\n'))
        };
    }
    let stop = stop.min(total);
    let region = if start <= stop {
        format!("{start}-{stop}")
    } else {
        "0 lines".into()
    };
    let text = format!("{display}  {region} of {total}{body}");
    let cursor = (end.is_none() && stop < total).then_some(stop + 1);
    let footer = cursor.map(|next| format!("… more lines remain; next starts at {next}."));
    let request = |start, end| {
        Replay::new(
            "show",
            vec![replay.arg(0).clone(), start, end],
            options.clone(),
        )
    };
    if let Some(search) = tools.search {
        search.accessed(&permit.path);
    }
    if is_window {
        return Ok(Window::Value(json!(if let Some(footer) = footer {
            format!("{text}\n{footer}")
        } else {
            text
        })));
    }
    Ok(Window::Page(Box::new(crate::Page {
        text,
        cursor: json!(cursor),
        next: cursor.map(|next| request(json!(next), Value::Null)),
        all: request(start_raw, end_raw),
        data: footer.map_or_else(|| json!({}), |footer| json!({"footer":footer})),
    })))
}

pub(crate) fn edit(
    files: &dyn Files,
    policy: &dyn Policy,
    caller: &Caller,
    args: &Replay,
) -> Result<(Value, Option<Value>), Error> {
    let old = args.arg(1);
    let new = args.arg(2);
    let single;
    let changes = if new.is_null() {
        old.as_array()
            .filter(|pairs| !pairs.is_empty())
            .ok_or_else(|| {
                Error::file(
                    "TypeError",
                    "edit: supply old and new text or a list of (old, new) pairs",
                )
            })?
    } else {
        single = vec![json!([old, new])];
        &single
    };
    let verbose = match args.options.get("verbose").unwrap_or_else(|| args.arg(3)) {
        Value::Null => false,
        Value::Bool(v) => *v,
        Value::String(_) | Value::Array(_) | Value::Object(_) | Value::Number(_) => {
            return Err(Error::file("TypeError", "edit: verbose must be boolean"));
        }
    };
    let requested = path_arg(args.arg(0))?;
    let path = spelling(requested);
    let permit = policy.path(caller, Access::Write, &path)?;
    let file = files.open_edit(caller, &permit, MAX_TEXT_BYTES)?;
    let before = decode(&permit.display, file.bytes())?;
    let after = vis_guest::runtime::file_text::edit_text(before, changes)
        .map_err(|error| Error::file(error.kind, error.message))?;
    let (preview, evidence) = edit_preview(requested, before, &after, verbose);
    if after != before {
        let current = policy.path(caller, Access::Write, &path)?;
        if current.path != permit.path {
            return Err(Error::changed(&permit.display));
        }
        file.commit(policy, caller, &current, after.as_bytes())?;
    }
    Ok((json!({"__vis_print__":null, "value":preview}), evidence))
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

fn change_counts(diff: &similar::TextDiff<'_, '_, '_, str>) -> (usize, usize) {
    let mut added = 0usize;
    let mut removed = 0usize;
    for op in diff
        .ops()
        .iter()
        .filter(|op| op.tag() != similar::DiffTag::Equal)
    {
        added = added.saturating_add(op.new_range().len());
        removed = removed.saturating_add(op.old_range().len());
    }
    (added, removed)
}

fn edit_preview(path: &str, before: &str, after: &str, verbose: bool) -> (String, Option<Value>) {
    use similar::TextDiff;
    if before == after {
        return ("No changes.".into(), None);
    }
    let lines = vis_guest::runtime::file_text::lines_inclusive;
    let old: Vec<_> = lines(before).collect();
    let new: Vec<_> = lines(after).collect();
    if !verbose && let Some((text, activity)) = single_line_preview(path, &old, &new) {
        return (text, Some(activity));
    }
    let diff = TextDiff::configure()
        .newline_terminated(true)
        .timeout(std::time::Duration::from_millis(250))
        .diff_slices(&old, &new);
    render_preview(path, &diff, verbose)
}

fn render_preview<'a>(
    path: &str,
    diff: &'a similar::TextDiff<'a, 'a, 'a, str>,
    verbose: bool,
) -> (String, Option<Value>) {
    let (added, removed) = change_counts(diff);
    let mut unified = diff.unified_diff();
    unified.context_radius(3);
    let preview = if verbose {
        let name = path
            .strip_prefix("./")
            .unwrap_or(path)
            .trim_start_matches('/');
        unified
            .header(&format!("a/{name}"), &format!("b/{name}"))
            .to_string()
    } else {
        let mut summary = diffstat(path, added, removed);
        for (index, hunk) in unified.iter_hunks().enumerate() {
            if index == 50 {
                summary.push_str("\n… more hunks.");
                break;
            }
            summary.push('\n');
            summary.push_str(&hunk.header().to_string());
        }
        summary
    };
    (preview, Some(activity_preview(path, diff, added, removed)))
}

/// A single replacement has exactly one hunk. Avoid hashing every line for it.
fn single_line_preview(path: &str, old: &[&str], new: &[&str]) -> Option<(String, Value)> {
    if old.len() != new.len() {
        return None;
    }
    let mut changes = old.iter().zip(new).enumerate().filter(|(_, (a, b))| a != b);
    let (index, (removed, added)) = changes.next()?;
    // Repeated lines can move a hunk. Let the full diff choose its placement.
    if changes.next().is_some() || old.contains(added) || new.contains(removed) {
        return None;
    }
    let start = index.saturating_sub(3);
    let len = old.len().min(index.saturating_add(4)) - start;
    let header = similar::udiff::UnifiedHunkHeader::new(&[similar::DiffOp::Replace {
        old_index: start,
        new_index: start,
        old_len: len,
        new_len: len,
    }])
    .to_string();
    let mut truncated = false;
    let lines = vec![
        json!({"kind":"hunk","text":header}),
        activity_line("deletion", removed, &mut truncated),
        activity_line("addition", added, &mut truncated),
    ];
    let preview = format!("{}\n{header}", diffstat(path, 1, 1));
    Some((preview, activity_diff(path, lines, 1, 1, truncated)))
}

fn activity_line(kind: &str, text: &str, truncated: &mut bool) -> Value {
    let text = text.trim_end_matches(['\r', '\n']);
    let mut line: String = text.chars().take(ACTIVITY_COLUMNS).collect();
    if line.len() < text.len() {
        line.push('…');
        *truncated = true;
    }
    json!({"kind":kind, "text":line})
}

fn activity_preview<'a>(
    path: &str,
    diff: &similar::TextDiff<'a, 'a, 'a, str>,
    added: usize,
    removed: usize,
) -> Value {
    use similar::ChangeTag;
    let mut lines = Vec::new();
    let mut shown = 0usize;
    let mut truncated = false;
    'hunks: for hunk in diff.unified_diff().context_radius(3).iter_hunks() {
        lines.push(json!({"kind":"hunk", "text":hunk.header().to_string()}));
        for change in hunk.iter_changes() {
            let kind = match change.tag() {
                ChangeTag::Equal => continue,
                ChangeTag::Insert => "addition",
                ChangeTag::Delete => "deletion",
            };
            lines.push(activity_line(kind, change.value(), &mut truncated));
            shown = shown.saturating_add(1);
            if shown == ACTIVITY_CHANGES {
                break 'hunks;
            }
        }
    }
    activity_diff(
        path,
        lines,
        added,
        removed,
        truncated || shown < added.saturating_add(removed),
    )
}

fn activity_diff(
    path: &str,
    lines: Vec<Value>,
    added: usize,
    removed: usize,
    truncated: bool,
) -> Value {
    json!({"kind":"diff", "text":path, "lines":lines,
        "additions":added,"deletions":removed,"modifications":0,
        "is_truncated":truncated,"is_redacted":false})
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
                        edit_preview("src", &before, &after, verbose),
                        render_preview("src", &full, verbose)
                    );
                }
            }
        }
    }
}
