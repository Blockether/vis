//! Runtime projection. Grants only come from the live worker policy.
use super::{Fields, SessionContext, Value, json};
use std::collections::BTreeSet;

fn environment(fields: &mut Fields, out: &mut Fields) {
    let mut env = map(fields.shift_remove("env"));
    optional(out, "environment", map(env.shift_remove("host")));
    let mut project = take(
        &mut map(env.shift_remove("project")),
        &[("kind", "kind"), ("primary_language", "language")],
    );
    if let Some(vc) = map(fields.shift_remove("vc")).shift_remove("kind") {
        project.insert("vc".into(), vc);
    }
    optional(out, "project", project);
}

fn apps_by_id(value: Option<Value>) -> Value {
    let mut apps = Fields::new();
    if let Some(Value::Array(rows)) = value {
        for row in rows {
            let mut app = map(Some(row));
            let Some(Value::String(id)) = app.shift_remove("id") else {
                continue;
            };
            apps.insert(id, Value::Object(app));
        }
    }
    Value::Object(apps)
}

fn map(value: Option<Value>) -> Fields {
    match value {
        Some(Value::Object(fields)) => fields,
        _ => Fields::new(),
    }
}

fn take(fields: &mut Fields, names: &[(&str, &str)]) -> Fields {
    names
        .iter()
        .filter_map(|&(from, to)| {
            fields
                .shift_remove(from)
                .filter(|v| !v.is_null())
                .map(|v| (to.to_owned(), v))
        })
        .collect()
}

fn optional(out: &mut Fields, key: &str, fields: Fields) {
    if !fields.is_empty() {
        out.insert(key.into(), Value::Object(fields));
    }
}

fn validate_roots(roots: &Fields, grants: &Fields) -> Result<(), &'static str> {
    let mut paths = BTreeSet::new();
    for (id, root) in roots {
        let fields = root.as_object().ok_or("Invalid root")?;
        let path = fields
            .get("path")
            .and_then(Value::as_str)
            .ok_or("Missing path")?;
        if id.trim().is_empty()
            || !std::path::Path::new(path).is_absolute()
            || !paths.insert(path)
            || fields
                .keys()
                .any(|k| !matches!(k.as_str(), "path" | "description" | "source"))
            || fields.get("description").is_some_and(|s| !s.is_string())
            || fields.get("source").is_some_and(|s| {
                !matches!(
                    s.as_str(),
                    Some("built-in" | "declared" | "project" | "session")
                )
            })
        {
            return Err("Invalid or duplicate root");
        }
    }
    for (id, mode) in grants {
        if !roots.contains_key(id) || !matches!(mode.as_str(), Some("read-only" | "read-write")) {
            return Err("Invalid filesystem grant");
        }
    }
    Ok(())
}

impl SessionContext {
    pub fn worker(mut session: Fields, rows: Vec<Value>) -> Result<Self, &'static str> {
        let mut roots = Fields::new();
        let mut grants = Fields::new();
        for mut row in rows {
            let fields = row.as_object_mut().ok_or("Invalid root")?;
            let Some(Value::String(id)) = fields.shift_remove("name") else {
                return Err("Missing root ID");
            };
            if let Some(mode) = fields.shift_remove("mode") {
                grants.insert(id.clone(), mode);
            } else if fields.get("source").and_then(Value::as_str) != Some("built-in") {
                return Err("Missing root mode");
            }
            if roots.insert(id, row).is_some() {
                return Err("Duplicate root ID");
            }
        }
        validate_roots(&roots, &grants)?;
        let access = session
            .get_mut("access")
            .and_then(Value::as_object_mut)
            .ok_or("Missing access")?;
        access.insert("filesystem".into(), Value::Object(grants));
        access.insert("changes_require".into(), json!("reload"));
        Ok(Self { session, roots })
    }

    pub fn project_root(&self) -> Option<&str> {
        self.roots.get("project")?.get("path")?.as_str()
    }

    pub fn runtime(self) -> Value {
        let mut fields = self.session;
        let mut identity = take(&mut fields, &[("id", "id"), ("runtime", "runtime")]);
        if self.roots.contains_key("project") {
            identity.insert("root".into(), json!("project"));
        }
        let mut out = take(
            &mut fields,
            &[
                ("scope", "scope"),
                ("access", "access"),
                ("symbols", "symbols"),
                ("omitted_images", "omitted_images"),
            ],
        );
        let mut agent = map(fields.shift_remove("agent"));
        agent.shift_remove("session_id");
        if agent.get("leader_id") == identity.get("id") {
            agent.shift_remove("leader_id");
        }
        optional(&mut out, "agent", agent);
        environment(&mut fields, &mut out);
        optional(
            &mut out,
            "goal",
            take(
                &mut fields,
                &[("goal_status", "status"), ("goal_objective", "objective")],
            ),
        );
        optional(
            &mut out,
            "budget",
            take(
                &mut map(fields.shift_remove("utilization")),
                &[
                    ("latest_measured_input_tokens", "input"),
                    ("model_input_limit", "limit"),
                    ("auto_compress_above", "compress_at"),
                ],
            ),
        );
        optional(
            &mut out,
            "council",
            take(
                &mut map(fields.shift_remove("council")),
                &[
                    ("default_group_id", "group"),
                    ("pending_replies", "pending"),
                ],
            ),
        );
        out.insert("apps".into(), apps_by_id(fields.shift_remove("apps")));
        for key in ["shells", "extensions"] {
            out.insert(key.into(), Value::Object(map(fields.shift_remove(key))));
        }
        out.insert("session".into(), Value::Object(identity));
        out.insert("filesystem".into(), Value::Object(self.roots));
        Value::Object(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::{load_fixture, validate_schema};

    #[test]
    fn reject_invalid_context_overlays_including_cross_references() {
        let valid = load_fixture("session-context");
        for (case, overlay) in load_fixture("session-context-invalid").as_object().unwrap() {
            let mut wire = valid.clone();
            wire.as_object_mut()
                .unwrap()
                .extend(overlay.as_object().unwrap().clone());
            if validate_schema("runtime-session", "session_context", &wire).is_ok() {
                let grants = wire["access"]["filesystem"].as_object().unwrap();
                assert!(
                    validate_roots(wire["filesystem"].as_object().unwrap(), grants).is_err(),
                    "accepted {case}"
                );
            }
        }
        for path in ["/shells/t1", "/shells/_more"] {
            let mut wire = valid.clone();
            wire["shells"][path.rsplit('/').next().unwrap()] = json!({"log_path":"/private"});
            assert!(validate_schema("runtime-session", "session_context", &wire).is_err());
        }
    }
}
