//! Render journal blobs as bounded unified diffs.

use serde_json::{Map, Value, json};

use super::{Blob, Change, Changes, MAX_BLOB, state::Store};

const MAX_CELLS: usize = 1_000_000;

pub(super) fn files(
    store: &Store,
    changes: Changes,
    full: bool,
    selected: Option<&str>,
) -> Result<Value, String> {
    let mut files = Vec::new();
    let mut bytes = 0_usize;
    let (mut images, mut recordings) = (MAX_BLOB, 2 * MAX_BLOB);
    for (path, change) in changes {
        if selected.is_some_and(|wanted| wanted != path) {
            continue;
        }
        if !store.allowed(&path) {
            return Err("Invalid path in Review journal.".into());
        }
        let before = text(store, change.before.as_ref())?;
        let after = text(store, change.after.as_ref())?;
        let (added, removed, diff) = match (before, after) {
            (Some(before), Some(after)) => unified(
                &path,
                &before,
                &after,
                full,
                change.before.as_ref(),
                change.after.as_ref(),
            ),
            _ => (0, 0, "Binary file or saved content unavailable.\n".into()),
        };
        bytes = bytes.saturating_add(diff.len());
        if bytes > MAX_BLOB || files.len() == 1000 {
            return Err("Review is too large. Select a single file or turn off full files.".into());
        }
        let mut file = Map::from_iter([
            ("path".into(), json!(path)),
            ("added".into(), json!(added)),
            ("removed".into(), json!(removed)),
            ("diff".into(), json!(diff)),
        ]);
        if let Some(mime) = media_type(&path) {
            let (remaining, limit) = if mime.starts_with("image/") {
                (&mut images, MAX_BLOB / 4)
            } else {
                (&mut recordings, MAX_BLOB)
            };
            add_media(store, &mut file, &change, mime, remaining, limit)?;
        }
        files.push(Value::Object(file));
    }

    Ok(Value::Array(files))
}

fn add_media(
    store: &Store,
    file: &mut Map<String, Value>,
    change: &Change,
    mime: &str,
    remaining: &mut usize,
    limit: usize,
) -> Result<(), String> {
    for (key, side) in [("before_url", &change.before), ("after_url", &change.after)] {
        let Some(blob) = side else { continue };
        let Some(data) = store
            .bytes(blob)?
            .filter(|data| data.len() <= limit.min(*remaining))
        else {
            file.insert(
                "preview_note".into(),
                json!("Media preview exceeds the size limit."),
            );
            continue;
        };
        *remaining = remaining.saturating_sub(data.len());
        file.insert(
            key.into(),
            json!(format!(
                "data:{mime};base64,{}",
                vis_codec::base64::base64_encode(&data)
            )),
        );
    }
    Ok(())
}

fn media_type(path: &str) -> Option<&'static str> {
    Some(
        match path.rsplit_once('.')?.1.to_ascii_lowercase().as_str() {
            "png" => "image/png",
            "jpg" | "jpeg" => "image/jpeg",
            "gif" => "image/gif",
            "webp" => "image/webp",
            "avif" => "image/avif",
            "mp3" => "audio/mpeg",
            "wav" => "audio/wav",
            "m4a" => "audio/mp4",
            "aac" => "audio/aac",
            "ogg" | "oga" | "opus" => "audio/ogg",
            "flac" => "audio/flac",
            "mp4" | "m4v" => "video/mp4",
            "webm" => "video/webm",
            "mov" => "video/quicktime",
            "ogv" => "video/ogg",
            _ => return None,
        },
    )
}

fn text(store: &Store, blob: Option<&Blob>) -> Result<Option<String>, String> {
    let Some(blob) = blob else {
        return Ok(Some(String::new()));
    };
    Ok(store.bytes(blob)?.and_then(|bytes| {
        (!bytes.contains(&0))
            .then(|| String::from_utf8(bytes).ok())
            .flatten()
    }))
}

#[derive(Clone, Copy)]
struct Row<'a> {
    tag: char,
    line: &'a str,
}

#[expect(
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects,
    reason = "the shared prefix and remaining shared suffix come from zips of both slices"
)]
fn rows<'a>(old: &[&'a str], new: &[&'a str]) -> Vec<Row<'a>> {
    let prefix = old.iter().zip(new).take_while(|(a, b)| a == b).count();
    let old_tail = &old[prefix..];
    let new_tail = &new[prefix..];
    let suffix = old_tail
        .iter()
        .rev()
        .zip(new_tail.iter().rev())
        .take_while(|(a, b)| a == b)
        .count();
    let old_mid = &old_tail[..old_tail.len() - suffix];
    let new_mid = &new_tail[..new_tail.len() - suffix];
    let mut rows = Vec::new();
    rows.extend(old[..prefix].iter().map(|line| Row { tag: ' ', line }));
    middle(old_mid, new_mid, &mut rows);
    rows.extend(
        old[old.len() - suffix..]
            .iter()
            .map(|line| Row { tag: ' ', line }),
    );
    rows
}

#[expect(
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects,
    reason = "caller bounds both line counts; the capped matrix has a padding row and column, and the walk checks each input cursor"
)]
fn middle<'a>(old: &[&'a str], new: &[&'a str], rows: &mut Vec<Row<'a>>) {
    let width = new.len() + 1;
    let cells = (old.len() + 1).saturating_mul(width);
    if old.is_empty() || new.is_empty() || cells > MAX_CELLS {
        rows.extend(old.iter().map(|line| Row { tag: '-', line }));
        rows.extend(new.iter().map(|line| Row { tag: '+', line }));
        return;
    }
    let mut lcs = vec![0_u32; cells];
    for (i, before) in old.iter().enumerate().rev() {
        for (j, after) in new.iter().enumerate().rev() {
            let index = i * width + j;
            lcs[index] = if before == after {
                1 + lcs[index + width + 1]
            } else {
                lcs[index + 1].max(lcs[index + width])
            };
        }
    }
    let (mut i, mut j) = (0, 0);
    while i < old.len() || j < new.len() {
        let index = i * width + j;
        if i < old.len() && j < new.len() && old[i] == new[j] {
            rows.push(Row {
                tag: ' ',
                line: old[i],
            });
            i += 1;
            j += 1;
        } else if i < old.len() && (j == new.len() || lcs[index + width] >= lcs[index + 1]) {
            rows.push(Row {
                tag: '-',
                line: old[i],
            });
            i += 1;
        } else {
            rows.push(Row {
                tag: '+',
                line: new[j],
            });
            j += 1;
        }
    }
}

fn unified(
    path: &str,
    old: &str,
    new: &str,
    full: bool,
    before: Option<&Blob>,
    after: Option<&Blob>,
) -> (usize, usize, String) {
    // Beside the matrix cap, bound line metadata for dense files such as blank lines.
    if old.lines().take(200_001).count() > 200_000 || new.lines().take(200_001).count() > 200_000 {
        return (0, 0, "File has too many lines to display.\n".into());
    }
    let old_lines: Vec<_> = old.split_inclusive('\n').collect();
    let new_lines: Vec<_> = new.split_inclusive('\n').collect();
    let rows = rows(&old_lines, &new_lines);
    let mut out = header(path, before, after);
    let (added, removed, hunks) = hunk_ranges(&rows, full);
    render_hunks(&mut out, &rows, hunks);
    (added, removed, out)
}

fn header(path: &str, before: Option<&Blob>, after: Option<&Blob>) -> String {
    let mut out = String::new();
    let old_path = before.map_or_else(
        || "/dev/null".into(),
        |_| format!("a/{}", path.escape_debug()),
    );
    let new_path = after.map_or_else(
        || "/dev/null".into(),
        |_| format!("b/{}", path.escape_debug()),
    );
    if let (Some(a), Some(b)) = (before, after)
        && a.mode != b.mode
    {
        out.push_str(&format!(
            "old mode 100{:03o}\nnew mode 100{:03o}\n",
            a.mode, b.mode
        ));
    }
    out.push_str(&format!("--- {old_path}\n+++ {new_path}\n"));
    out
}

#[expect(
    clippy::arithmetic_side_effects,
    reason = "rows contain at most 400000 lines, so counts and context offsets fit usize"
)]
fn hunk_ranges(rows: &[Row<'_>], full: bool) -> (usize, usize, Vec<(usize, usize)>) {
    let mut hunks: Vec<(usize, usize)> = Vec::new();
    let mut added = 0;
    let mut removed = 0;
    for (i, row) in rows.iter().enumerate() {
        match row.tag {
            '+' => added += 1,
            '-' => removed += 1,
            _ => continue,
        }
        let lo = if full { 0 } else { i.saturating_sub(3) };
        let hi = if full {
            rows.len()
        } else {
            (i + 4).min(rows.len())
        };
        if let Some((_, end)) = hunks.last_mut().filter(|(_, end)| lo <= *end) {
            *end = hi;
        } else {
            hunks.push((lo, hi));
        }
    }
    if full && hunks.is_empty() && !rows.is_empty() {
        hunks.push((0, rows.len()));
    }
    (added, removed, hunks)
}

#[expect(
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects,
    reason = "hunk_ranges returns sorted disjoint ranges inside rows; the line counters never exceed the bounded row count plus one"
)]
fn render_hunks(out: &mut String, rows: &[Row<'_>], hunks: Vec<(usize, usize)>) {
    let mut index = 0;
    let (mut old_line, mut new_line) = (0, 0);
    for (low, high) in hunks {
        old_line += rows[index..low].iter().filter(|row| row.tag != '+').count();
        new_line += rows[index..low].iter().filter(|row| row.tag != '-').count();
        let hunk = &rows[low..high];
        let old_count = hunk.iter().filter(|row| row.tag != '+').count();
        let new_count = hunk.iter().filter(|row| row.tag != '-').count();
        let old_start = old_line + usize::from(old_count != 0);
        let new_start = new_line + usize::from(new_count != 0);
        out.push_str(&format!(
            "@@ -{old_start},{old_count} +{new_start},{new_count} @@\n"
        ));
        for row in hunk {
            out.push(row.tag);
            out.push_str(row.line);
            if !row.line.ends_with('\n') {
                out.push_str("\n\\ No newline at end of file\n");
            }
        }
        index = high;
        old_line += old_count;
        new_line += new_count;
    }
}
