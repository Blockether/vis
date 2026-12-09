use super::*;
use std::collections::{BTreeMap, BTreeSet};

pub(super) struct Record {
    extension: Option<String>,
    head: Value,
    row: Value,
}

impl Record {
    pub(super) fn new(raw: &Value, row: Value) -> Self {
        Self {
            extension: raw["extension"].as_str().map(str::to_owned),
            head: Value::Object(take(
                &raw["group_head"],
                &[
                    "operation",
                    "summary",
                    "summary_format",
                    "result_summary",
                    "result_format",
                ],
            )),
            row,
        }
    }

    fn handle(&self) -> Option<(Option<&str>, &str)> {
        self.row["handle_id"]
            .as_str()
            .map(|id| (self.extension.as_deref(), id))
    }

    fn token(&self) -> Option<&str> {
        (self.row["presenter"] == "observation")
            .then(|| self.row["group_token"].as_str())
            .flatten()
    }
}

fn unique(values: impl IntoIterator<Item = Value>) -> Vec<Value> {
    let mut list = Vec::new();
    for value in values {
        if !list.contains(&value) {
            list.push(value);
        }
    }
    list
}

fn text(value: &Value) -> Option<Value> {
    value
        .as_str()
        .filter(|s| !s.is_empty())
        .map(|s| json!({"type":"text","text":s}))
}

fn receipt(rows: &[&Record]) -> Value {
    let Some((last, previous)) = rows.split_last() else {
        return Value::Null;
    };
    let current = &last.row;
    let views = previous
        .iter()
        .map(|r| &r.row["presentation"])
        .filter(|v| v.is_object())
        .collect::<Vec<_>>();
    let mut latest = current["presentation"].as_object().cloned().unwrap_or_else(|| {
        take(&json!({"headline":views.last().and_then(|v|v["headline"].as_str()).unwrap_or("Activity"),"summary":current["result_summary"].as_str().or_else(||current["summary"].as_str()).unwrap_or_default(),"content":[]}), &["headline","summary","content"])
    });
    let mut visible = latest
        .get("content")
        .into_iter()
        .flat_map(array)
        .cloned()
        .collect::<Vec<_>>();
    visible.extend(
        [
            latest.get("summary").and_then(text),
            text(&current["result_summary"]),
        ]
        .into_iter()
        .flatten(),
    );
    let older = unique(
        previous
            .iter()
            .flat_map(|r| {
                let v = &r.row["presentation"];
                let content = array(&v["content"]).cloned().collect::<Vec<_>>();
                if content.is_empty() {
                    [text(&v["summary"]), text(&r.row["result_summary"])]
                        .into_iter()
                        .flatten()
                        .collect()
                } else {
                    content
                }
            })
            .filter(|v| !visible.contains(v)),
    );
    let mut sections = latest
        .remove("sections")
        .and_then(|v| {
            if let Value::Array(a) = v {
                Some(a)
            } else {
                None
            }
        })
        .unwrap_or_default();
    let old_sections = unique(
        views
            .iter()
            .flat_map(|r| array(&r["sections"]))
            .filter(|v| !sections.contains(v))
            .cloned(),
    );
    let errors = unique(rows.iter().filter_map(|r| text(&r.row["error_summary"])));
    if current["state"] == "failed" {
        latest.insert("headline".into(), json!("Activity failed"));
        latest.insert(
            "summary".into(),
            current
                .get("error_summary")
                .unwrap_or(&current["summary"])
                .clone(),
        );
    }
    if !older.is_empty() {
        sections.push(json!({"headline":"Earlier details","summary":format!("{} distinct items",older.len()),"content":older}));
    }
    sections.extend(old_sections);
    if !errors.is_empty() {
        sections.push(json!({"headline":"Errors","summary":format!("{} distinct errors",errors.len()),"content":errors}));
    }
    if !sections.is_empty() {
        latest.insert("sections".into(), Value::Array(sections));
    }
    Value::Object(latest)
}

fn grouped(rows: &[&Record], observation: bool) -> Value {
    let (Some(first), Some(last)) = (rows.first(), rows.last()) else {
        return Value::Null;
    };
    let row = &first.row;
    let view = (!observation).then(|| receipt(rows));
    let state = if observation {
        ["failed", "cancelled", "running"]
            .into_iter()
            .find(|state| rows.iter().any(|r| r.row["state"] == *state))
            .unwrap_or("succeeded")
    } else {
        last.row["state"].as_str().unwrap_or("idle")
    };
    let summary = view
        .as_ref()
        .and_then(|v| v["summary"].as_str())
        .filter(|v| !v.is_empty())
        .or_else(|| first.head["summary"].as_str())
        .map_or_else(
            || {
                if observation {
                    format!("observations · {} operations", rows.len())
                } else {
                    row["summary"].as_str().unwrap_or_default().into()
                }
            },
            str::to_owned,
        );
    let operation = if observation {
        first.head["operation"].as_str().unwrap_or("observations")
    } else {
        row["operation"].as_str().unwrap_or_default()
    };
    let resources = unique(
        rows.iter()
            .flat_map(|r| array(&r.row["resources"]))
            .cloned(),
    )
    .into_iter()
    .take(8)
    .collect::<Vec<_>>();
    let duration = rows
        .iter()
        .filter_map(|r| r.row["duration_ms"].as_i64())
        .fold(0_i64, i64::saturating_add);
    let mut group = json!({"id":format!("group-{}",row["group_token"].as_str().or_else(||row["id"].as_str()).unwrap_or_default()),"sequence":row["sequence"],"operation":operation,
        "presenter":row["presenter"],"signal":row["signal"],"state":state,"summary":summary,"duration_ms":duration,"resources":resources,"evidence":[],
        "children":rows.iter().map(|r|&r.row).collect::<Vec<_>>()});
    if let Some(view) = view {
        group["presentation"] = view;
        group["handle_id"] = row["handle_id"].clone();
    } else {
        group["fallback"] = fallback(&group);
    }
    if let Some(fields) = group.as_object_mut() {
        fields.extend(take(
            &first.head,
            &["summary_format", "result_summary", "result_format"],
        ));
    }
    group
}

pub(super) fn rows<'a>(rows: impl Iterator<Item = &'a Record>) -> Vec<Value> {
    let rows = rows.collect::<Vec<_>>();
    let mut by_handle = BTreeMap::<_, Vec<_>>::new();
    for row in &rows {
        if let Some(key) = row.handle() {
            by_handle.entry(key).or_default().push(*row);
        }
    }
    let mut emitted = BTreeSet::new();
    let mut result = Vec::new();
    let mut iter = rows.into_iter().peekable();
    while let Some(row) = iter.next() {
        if let Some(key) = row.handle()
            && let Some(members) = by_handle.get(&key)
            && members.len() > 1
            && !members.iter().all(|r| r.row["presenter"] == "shell")
        {
            if emitted.insert(key) {
                result.push(grouped(members, false));
            }
        } else if let Some(token) = row.token() {
            let mut members = vec![row];
            while let Some(peer) = iter
                .peek()
                .copied()
                .filter(|r| r.token() == Some(token) && r.handle().is_none())
            {
                members.push(peer);
                iter.next();
            }
            result.push(if members.len() > 1 {
                grouped(&members, true)
            } else {
                row.row.clone()
            });
        } else {
            result.push(row.row.clone());
        }
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(
        sequence: i64,
        presenter: &str,
        key: &str,
        value: &str,
        state: &str,
        summary: &str,
    ) -> Record {
        let mut row = json!({"id":format!("row-{sequence}"),"sequence":sequence,"operation":"cat","presenter":presenter,"state":state,"classification":"observation","summary":summary});
        row[key] = json!(value);
        Record::new(&row, project(&row).unwrap())
    }

    #[test]
    fn groups_observations_and_handle_updates_without_losing_evidence() {
        let projection = rows(
            [
                record(
                    1,
                    "observation",
                    "group_token",
                    "find",
                    "succeeded",
                    "first",
                ),
                record(2, "observation", "group_token", "find", "failed", "second"),
                record(3, "generic", "handle_id", "run", "running", "start"),
                record(4, "generic", "handle_id", "run", "succeeded", "end"),
            ]
            .iter(),
        );
        assert_eq!(projection.len(), 2);
        assert_eq!(projection[0]["id"], "group-find");
        assert_eq!(projection[0]["state"], "failed");
        assert_eq!(projection[0]["children"][1]["summary"], "second");
        assert_eq!(projection[1]["state"], "succeeded");
        assert_eq!(projection[1]["presentation"]["summary"], "end");
        assert_eq!(projection[1]["children"][0]["summary"], "start");
    }
}
