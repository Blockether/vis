use serde_json::Value;
use std::ops::Range;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Suggestion {
    pub name: String,
    pub usage: String,
    pub description: String,
    pub selected: bool,
    pub path: Option<String>,
}

pub fn clamp(index: usize, delta: isize, total: usize) -> usize {
    index
        .saturating_add_signed(delta)
        .min(total.saturating_sub(1))
}

pub fn command_name(command: &Value) -> &str {
    command["slash/name"]
        .as_str()
        .or(command["name"].as_str())
        .or(command["id"].as_str())
        .unwrap_or_default()
        .trim()
        .trim_start_matches('/')
        .trim_start()
}
fn string<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or_default()
}

pub fn usage(command: &Value) -> String {
    if let Some(usage) = command["slash/usage"].as_str() {
        return usage.to_owned();
    }
    let mut result = format!("/{}", command_name(command));
    for arg in command["args"]
        .as_array()
        .or(command["cmd/args"].as_array())
        .into_iter()
        .flatten()
    {
        let name = arg["name"]
            .as_str()
            .or(arg["cmd.arg/name"].as_str())
            .unwrap_or_default();
        let required = arg["required"] == true;
        result.push(' ');
        if !required {
            result.push('[');
        }
        if string(arg, "kind") == "flag" {
            if !name.starts_with("--") {
                result.push_str("--");
            }
            result.push_str(name);
            if string(arg, "type") != "boolean" {
                result.push_str(&format!(" <{name}>"));
            }
        } else {
            result.push_str(&format!("<{name}>"));
        }
        if !required {
            result.push(']');
        }
    }
    result
}

pub fn slash_query(text: &str) -> Option<(&str, Option<&str>)> {
    let rest = text.trim_start().strip_prefix('/')?;
    if rest.starts_with('/') {
        return None;
    }
    Some(
        rest.split_once(char::is_whitespace)
            .map_or((rest, None), |(q, args)| (q, Some(args.trim_start()))),
    )
}

pub fn exact<'a>(text: &str, commands: &'a [Value]) -> Option<(&'a Value, String)> {
    let (query, args) = slash_query(text)?;
    commands
        .iter()
        .find(|cmd| command_name(cmd).to_lowercase() == query.to_lowercase())
        .map(|cmd| (cmd, args.unwrap_or_default().to_owned()))
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum Score {
    Prefix(String),
    Substring(usize),
    Subsequence(usize),
}
fn score(q: &str, name: &str, haystack: &str) -> Option<Score> {
    if q.is_empty() {
        return Some(Score::Prefix(String::new()));
    }
    if name.starts_with(q) {
        return Some(Score::Prefix(name.to_owned()));
    }
    if let Some(idx) = haystack.find(q) {
        return Some(Score::Substring(idx));
    }
    let mut index = 0;
    let mut gap = 0;
    for ch in q.chars() {
        let skipped = haystack[index..].find(ch)?;
        gap += skipped;
        index += skipped + ch.len_utf8();
    }
    Some(Score::Subsequence(gap))
}

pub fn slash(text: &str, commands: &[Value], selected: usize, limit: usize) -> Vec<Suggestion> {
    let Some((q, None)) = slash_query(text) else {
        return Vec::new();
    };
    let q = q.to_lowercase();
    let mut scored: Vec<_> = commands
        .iter()
        .filter_map(|cmd| {
            let name = command_name(cmd);
            if name.is_empty() || (q.is_empty() && name.starts_with("skill:")) {
                return None;
            }
            let label = string(cmd, "label");
            let doc = string(cmd, "doc");
            let s = score(
                &q,
                &name.to_lowercase(),
                &format!("{name} {label} {doc}").to_lowercase(),
            )?;
            Some((s, cmd))
        })
        .collect();
    scored.sort_by(|(a, _), (b, _)| a.cmp(b));
    scored.truncate(limit);
    let index = clamp(selected, 0, scored.len());
    scored
        .into_iter()
        .enumerate()
        .map(|(i, (_, cmd))| Suggestion {
            name: command_name(cmd).to_owned(),
            usage: usage(cmd),
            selected: i == index,
            path: None,
            description: cmd["label"]
                .as_str()
                .or(cmd["doc"].as_str())
                .unwrap_or_default()
                .into(),
        })
        .collect()
}

pub fn mention_at(head: &str) -> Option<(&str, Range<usize>)> {
    let word = head.rsplit(char::is_whitespace).next()?;
    let q = word.strip_prefix('@')?;
    (!q.starts_with('@')).then_some((q, head.len() - word.len()..head.len()))
}

pub fn file_mention(path: &str) -> String {
    if path.contains(char::is_whitespace) {
        format!("@\"{path}\"")
    } else {
        format!("@{path}")
    }
}

fn status_glyph(status: &str) -> String {
    match status {
        "modified" => "M",
        "untracked" => "?",
        "added" | "created" | "new" | "staged" => "A",
        "deleted" => "D",
        "renamed" => "R",
        "copied" => "C",
        "conflict" | "conflicted" | "unmerged" => "U",
        "typechange" => "T",
        "ignored" => "I",
        "clean" => "",
        _ => {
            return status
                .chars()
                .next()
                .into_iter()
                .flat_map(char::to_uppercase)
                .collect();
        }
    }
    .to_owned()
}

pub const FILE_LIMIT: usize = 20;

pub fn files(rows: &[Value], selected: usize) -> Vec<Suggestion> {
    let mut mapped: Vec<_> = rows
        .iter()
        .take(FILE_LIMIT)
        .filter_map(|row| {
            let path = row["path"].as_str()?.to_owned();
            let status = status_glyph(string(row, "status_label"));
            let description = [string(row, "size_label"), string(row, "age_label"), &status]
                .into_iter()
                .filter(|s| !s.trim().is_empty())
                .collect::<Vec<_>>()
                .join(" · ");
            Some(Suggestion {
                name: path.clone(),
                usage: path.clone(),
                path: Some(path),
                description,
                selected: false,
            })
        })
        .collect();
    let idx = clamp(selected, 0, mapped.len());
    if let Some(row) = mapped.get_mut(idx) {
        row.selected = true;
    }
    mapped
}
