//! Display groups from the Java renderer: adjacent code shares one set of bands.
use super::model::{language, list, nonblank, source, text};
use serde_json::{Value, json};

pub(super) struct Group {
    pub step: usize,
    pub form: usize,
    pub value: Value,
}

fn code(form: &Value) -> bool {
    !source(form).is_empty()
        && if form["block_kind"].is_null() {
            text(form, "tag") != "user-bash" && language(form) == "python"
        } else {
            text(form, "block_kind") == "code"
        }
}

pub(super) fn groups(run: &[(usize, &Value)]) -> Vec<Group> {
    let mut groups: Vec<Vec<(usize, usize, &Value)>> = Vec::new();
    for &(step, value) in run {
        for (number, form) in list(value, "forms").iter().enumerate() {
            if code(form)
                && nonblank(text(form, "comment")).is_none()
                && groups.last().is_some_and(|g| code(g.last().unwrap().2))
            {
                groups.last_mut().unwrap().push((step, number, form));
            } else {
                groups.push(vec![(step, number, form)]);
            }
        }
    }
    groups
        .into_iter()
        .map(|forms| {
            let (step, form, first) = forms[0];
            let mut value = first.clone();
            let sources: Vec<Value> = forms
                .iter()
                .map(|(_, _, f)| f["activity"].clone())
                .collect();
            let mut receipts = Vec::new();
            for (scope, activity) in sources.iter().enumerate() {
                let mut rows = list(activity, "rows").to_vec();
                rows.sort_by_key(|r| r["sequence"].as_u64().unwrap_or_default());
                for mut row in rows {
                    scope_row(&mut row, scope);
                    row["sequence"] = json!(receipts.len());
                    receipts.push(row);
                }
            }
            if forms.len() > 1 {
                value["code"] = json!(
                    forms
                        .iter()
                        .map(|(_, _, f)| source(f))
                        .collect::<Vec<_>>()
                        .join("\n\n")
                );
                value.as_object_mut().unwrap().remove("display_code");
                value["display_language"] = json!(language(first));
                value["stdout"] = json!(
                    forms
                        .iter()
                        .filter_map(|(_, _, f)| nonblank(text(f, "stdout")))
                        .collect::<Vec<_>>()
                        .join("\n")
                );
                value["duration_ms"] = if forms
                    .iter()
                    .all(|(_, _, f)| f["duration_ms"].as_u64().is_some())
                {
                    json!(
                        forms
                            .iter()
                            .map(|(_, _, f)| f["duration_ms"].as_u64().unwrap())
                            .fold(0_u64, u64::saturating_add)
                    )
                } else {
                    Value::Null
                };
                let errors: Vec<_> = forms
                    .iter()
                    .map(|(_, _, f)| f["error"].clone())
                    .filter(|e| !e.is_null())
                    .collect();
                value["error"] = errors.first().cloned().unwrap_or(Value::Null);
                value["group_errors"] = json!(errors);
            }
            if sources.iter().any(|a| !a.is_null()) {
                value["activity"] = json!({"rows": receipts, "sources": sources});
            }
            Group { step, form, value }
        })
        .collect()
}

fn scope_row(row: &mut Value, scope: usize) {
    row["id"] = json!(format!("{scope}:{}", text(row, "id")));
    if let Some(children) = row["children"].as_array_mut() {
        for child in children {
            scope_row(child, scope);
        }
    }
}
