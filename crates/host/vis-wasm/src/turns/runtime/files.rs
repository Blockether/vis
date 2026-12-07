//! Confined UTF-8 session files in the browser OPFS sidecar.

use super::field;
use crate::{SqliteStore, sqlite::statement};
use serde_json::{Value, json};
use std::fmt::Write;
use vis_guest::runtime::{Fault, ToolBinding, services, workspace};

const MAX_FILE: usize = 128 * 1024;
const MAX_FILES: usize = 128;
const MAX_PATH: usize = 512;
const MAX_RESULT: usize = 32 * 1024;

pub(super) fn bindings() -> impl Iterator<Item = ToolBinding> {
    services::file_bindings()
        .into_iter()
        .filter(|row| {
            matches!(
                row.tool.as_str(),
                "session.show" | "session.edit" | "session.ls"
            )
        })
        .chain([
            services::binding(
                "session.write",
                &["path", "text"],
                &[],
                "Write a UTF-8 workspace file.",
            ),
            services::binding(
                "session.grep",
                &[],
                &["query", "path", "limit"],
                "Search workspace text for a literal string.",
            ),
        ])
}

pub(super) fn claims(service: &str) -> bool {
    matches!(
        service,
        "session.show" | "session.edit" | "session.ls" | "session.write" | "session.grep"
    )
}

fn file_error(kind: &str, message: impl Into<String>) -> Value {
    json!({"__vis_file_error__":{"kind":kind,"message":message.into()}})
}

fn invalid() -> Fault {
    Fault {
        code: "invalid-request".into(),
        message: "Invalid workspace file request.".into(),
        data: None,
    }
}

fn path(value: &Value) -> Result<String, Fault> {
    let input = value.as_str().ok_or_else(invalid)?;
    if input.starts_with('/')
        || input.len() > MAX_PATH
        || input.contains(['\\', ':'])
        || input.chars().any(char::is_control)
        || input.split('/').any(|p| p == "..")
    {
        return Err(invalid());
    }
    Ok(input
        .split('/')
        .filter(|p| !matches!(*p, "" | "."))
        .collect::<Vec<_>>()
        .join("/"))
}

async fn db(store: &SqliteStore, sid: &str, sql: &str, values: Value) -> Result<Value, Fault> {
    let mut res = store
        .session_sidecar(sid, &[statement(sql, values)])
        .await
        .map_err(|_| super::host_unavailable())?;
    res.get_mut(0)
        .map(Value::take)
        .ok_or_else(super::host_unavailable)
}

async fn read(store: &SqliteStore, sid: &str, path: &str) -> Result<Option<String>, Fault> {
    let res = db(
        store,
        sid,
        "SELECT body FROM browser_workspace_file WHERE sid=?1 AND path=?2",
        json!([sid, path]),
    )
    .await?;
    Ok(res
        .get(0)
        .and_then(|row| field(row, "body").as_str())
        .map(str::to_owned))
}

async fn store_text(
    store: &SqliteStore,
    sid: &str,
    path: &str,
    text: &str,
    before: Option<&str>,
) -> Result<Value, Fault> {
    if path.is_empty() {
        return Err(invalid());
    }
    if text.len() > MAX_FILE {
        return Ok(file_error(
            "ValueError",
            "The workspace file exceeds 128 KiB.",
        ));
    }
    let res = if let Some(before) = before {
        db(store, sid, "UPDATE browser_workspace_file SET body=?3 WHERE sid=?1 AND path=?2 AND body=?4 RETURNING path", json!([sid, path, text, before])).await?
    } else {
        db(
            store,
            sid,
            "INSERT INTO browser_workspace_file SELECT ?1,?2,?3 \
            WHERE (SELECT count(*) FROM browser_workspace_file WHERE sid=?1) < ?4 \
            OR EXISTS (SELECT 1 FROM browser_workspace_file WHERE sid=?1 AND path=?2) \
            ON CONFLICT(sid,path) DO UPDATE SET body=excluded.body RETURNING path",
            json!([sid, path, text, MAX_FILES]),
        )
        .await?
    };
    if res.get(0).is_some_and(|row| field(row, "path").is_string()) {
        Ok(json!({"path":path,"size":text.len()}))
    } else if before.is_some() {
        Ok(file_error(
            "RuntimeError",
            "The file changed during the call; no edit was written.",
        ))
    } else {
        Ok(file_error("ValueError", "The browser workspace is full."))
    }
}

fn edit(before: &str, request: &Value) -> Result<Result<(String, String), Value>, Fault> {
    let single;
    let changes = if field(request, "new").is_null() {
        field(request, "old")
            .as_array()
            .filter(|a| !a.is_empty() && a.len() <= MAX_FILES)
            .ok_or_else(invalid)?
    } else {
        single = vec![json!([field(request, "old"), field(request, "new")])];
        &single
    };
    Ok(
        workspace::edit_text(before, changes)
            .map_err(|error| file_error(error.kind, error.message)),
    )
}

fn positive(value: &Value, default: usize) -> Result<usize, Fault> {
    if value.is_null() {
        return Ok(default);
    }
    value
        .as_u64()
        .and_then(|n| usize::try_from(n).ok())
        .filter(|n| *n != 0)
        .ok_or_else(invalid)
}

pub(super) async fn call(
    store: &SqliteStore,
    sid: &str,
    service: &str,
    request: Value,
) -> Result<Value, Fault> {
    let name = match service {
        "session.ls" => {
            if field(&request, "paths").is_null() {
                String::new()
            } else {
                path(field(&request, "paths"))?
            }
        }
        "session.grep" if field(&request, "path").is_null() => String::new(),
        _ => path(field(&request, "path"))?,
    };
    match service {
        "session.write" => {
            store_text(
                store,
                sid,
                &name,
                field(&request, "text").as_str().ok_or_else(invalid)?,
                None,
            )
            .await
        }
        "session.show" | "session.edit" => {
            let Some(text) = read(store, sid, &name).await? else {
                return Ok(file_error(
                    "FileNotFoundError",
                    format!("{name}: no such workspace file."),
                ));
            };
            if service == "session.edit" {
                let (after, preview) = match edit(&text, &request)? {
                    Ok(result) => result,
                    Err(error) => return Ok(error),
                };
                if after != text {
                    let result = store_text(store, sid, &name, &after, Some(&text)).await?;
                    if result.get("__vis_file_error__").is_some() {
                        return Ok(result);
                    }
                }
                return Ok(json!({"value":preview}));
            }
            let start = positive(field(&request, "start"), 1)?;
            let end = positive(field(&request, "end"), usize::MAX)?;
            let limit = positive(field(&request, "limit"), 250)?;
            if end < start {
                return Err(invalid());
            }
            let total = workspace::lines(&text).count();
            let end = end
                .min(total)
                .min(start.saturating_add(limit.saturating_sub(1)));
            let range = if end < start {
                "0 lines".into()
            } else {
                format!("{start}-{end}")
            };
            let mut out = format!("{name}  {range} of {total}");
            for (i, (_, line)) in workspace::lines(&text)
                .enumerate()
                .take(end)
                .skip(start.saturating_sub(1))
            {
                if out.len().saturating_add(line.len()).saturating_add(40) > MAX_RESULT {
                    out.push_str("\n… more text remains.");
                    break;
                }
                let _ = write!(out, "\n{}│ {line}", i.saturating_add(1));
            }
            Ok(json!(out))
        }
        "session.ls" => {
            let rows = db(
                store,
                sid,
                "SELECT path FROM browser_workspace_file WHERE sid=?1 ORDER BY path",
                json!([sid]),
            )
            .await?;
            let base = if name.is_empty() {
                name.clone()
            } else {
                format!("{name}/")
            };
            let options = field(&request, "options");
            if options.as_object().is_some_and(|o| {
                o.keys()
                    .any(|key| !matches!(key.as_str(), "depth" | "is_hidden" | "as_paths"))
            }) {
                return Err(super::host_unavailable());
            }
            let depth = field(options, "depth").as_u64().unwrap_or(1);
            let hidden = field(options, "is_hidden").as_bool() == Some(true);
            let entries = rows
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(|row| field(row, "path").as_str())
                .filter(|p| {
                    *p == name
                        || p.strip_prefix(&base).is_some_and(|tail| {
                            u64::try_from(tail.split('/').count()).is_ok_and(|n| n <= depth)
                        })
                })
                .filter(|p| hidden || p.split('/').all(|part| !part.starts_with('.')))
                .collect::<Vec<_>>();
            if field(options, "as_paths").as_bool() == Some(true) {
                Ok(json!(entries))
            } else {
                Ok(json!(entries.join("\n")))
            }
        }
        "session.grep" => {
            // Match on the store before transferring the matching lines to the guest.
            let query = field(&request, "query")
                .as_str()
                .filter(|q| !q.is_empty() && q.len() <= 512)
                .ok_or_else(invalid)?;
            let limit = positive(field(&request, "limit"), 100)?.min(250);
            let base = if name.is_empty() {
                name.clone()
            } else {
                format!("{name}/")
            };
            let rows = db(
                store,
                sid,
                "SELECT path FROM browser_workspace_file WHERE sid=?1 \
                AND (path=?2 OR substr(path,1,length(?3))=?3) AND instr(body,?4)>0 ORDER BY path",
                json!([sid, name, base, query]),
            )
            .await?;
            let mut out = String::new();
            let mut hits = 0_usize;
            for row in rows.as_array().into_iter().flatten() {
                let Some(path) = field(row, "path").as_str() else {
                    continue;
                };
                let Some(text) = read(store, sid, path).await? else {
                    continue;
                };
                for (i, line) in text
                    .lines()
                    .enumerate()
                    .filter(|(_, line)| line.contains(query))
                {
                    if hits == limit
                        || out
                            .len()
                            .saturating_add(line.len())
                            .saturating_add(path.len())
                            .saturating_add(40)
                            > MAX_RESULT
                    {
                        return Ok(json!(out));
                    }
                    let _ = writeln!(out, "{path}:{}: {line}", i.saturating_add(1));
                    hits = hits.saturating_add(1);
                }
            }
            Ok(json!(out))
        }
        _ => Err(super::host_unavailable()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn files_stay_in_the_virtual_workspace() {
        for name in [
            "/etc/hosts",
            "//test",
            "folder/../secret",
            "C:temp",
            "x\\y",
            "a\0b",
        ] {
            assert!(path(&json!(name)).is_err(), "{name}");
        }
        assert_eq!(
            path(&json!("./notes//skip/./todo")).unwrap(),
            "notes/skip/todo"
        );
    }

    #[test]
    fn ambiguous_edit_does_not_produce_a_replacement() {
        assert!(
            edit("x\nx", &json!({"old":"x","new":"y"}))
                .unwrap()
                .is_err()
        );
        let (after, _) = edit("x\ny", &json!({"old":[["x","new"],["y","last"]]}))
            .unwrap()
            .unwrap();
        assert_eq!(after, "new\nlast");
    }
}
