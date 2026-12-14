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
    for (i, (_, row)) in lines(text).enumerate() {
        total = i + 1;
        if (start..=stop).contains(&total) {
            let _ = write!(body, "\n{total}│ {row}");
        }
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
) -> Result<Value, Error> {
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
    let path = spelling(path_arg(args.arg(0))?);
    let permit = policy.path(caller, Access::Write, &path)?;
    let file = files.open_edit(caller, &permit, MAX_TEXT_BYTES)?;
    let before = decode(&permit.display, file.bytes())?;
    let (after, preview) = vis_guest::runtime::file_text::edit_text(before, changes, verbose)
        .map_err(|error| Error::file(error.kind, error.message))?;
    if after != before {
        let current = policy.path(caller, Access::Write, &path)?;
        if current.path != permit.path {
            return Err(Error::changed(&permit.display));
        }
        file.commit(policy, caller, &current, after.as_bytes())?;
    }
    Ok(json!({"__vis_print__":null, "value":preview}))
}
