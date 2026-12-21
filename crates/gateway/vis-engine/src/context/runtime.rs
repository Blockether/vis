//! Runtime projection. Grants only come from the live worker policy.
use super::{
    Agent, Council, Environment, Fields, Position, SessionContext, Value, WorkerAccess, decode,
    json,
};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum RootMode {
    ReadOnly,
    ReadWrite,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum RootSource {
    Project,
    Declared,
    BuiltIn,
    Session,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Root {
    #[serde(skip_serializing)]
    pub name: String,
    pub path: std::path::PathBuf,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub source: RootSource,
    #[serde(skip_serializing)]
    pub mode: Option<RootMode>,
}

fn validate_roots(roots: &BTreeMap<String, Root>) -> Result<(), &'static str> {
    let mut paths = BTreeSet::new();
    for (id, root) in roots {
        if id.trim().is_empty()
            || !root.path.is_absolute()
            || root.path.to_str().is_none()
            || !paths.insert(&root.path)
            || (id == "project") != (root.source == RootSource::Project)
            || root.mode.is_none() != (root.source == RootSource::BuiltIn)
        {
            return Err("Invalid or duplicate root");
        }
    }
    Ok(())
}

fn optional(out: &mut Fields, key: &str, mut value: Value) {
    if let Some(fields) = value.as_object_mut() {
        fields.retain(|_, v| !v.is_null());
        if !fields.is_empty() {
            out.insert(key.into(), value);
        }
    }
}

fn runtime_access(policy: &WorkerAccess, roots: BTreeMap<String, Root>) -> Value {
    let grants = roots
        .into_iter()
        .filter_map(|(id, root)| root.mode.map(|mode| (id, json!(mode))))
        .collect();
    let mut access = json!(policy);
    if let Some(fields) = access.as_object_mut() {
        fields.insert("filesystem".into(), Value::Object(grants));
        fields.insert("changes_require".into(), json!("reload"));
    }
    access
}

fn runtime_environment(
    out: &mut Fields,
    env: Environment,
    clock: Option<String>,
    vc: Option<&str>,
) {
    let mut host = json!(env.host.unwrap_or_default());
    if let (Some(fields), Some(clock)) = (host.as_object_mut(), clock) {
        fields.insert("clock".into(), clock.into());
    }
    optional(out, "environment", host);
    let project = env.project.unwrap_or_default();
    optional(
        out,
        "project",
        json!({"kind":project.kind,"language":project.primary_language,"vc":vc}),
    );
}

impl SessionContext {
    pub fn worker(session: Fields, rows: Vec<Value>) -> Result<Self, &'static str> {
        let session = Value::Object(session);
        let rows = rows
            .into_iter()
            .map(serde_json::from_value)
            .collect::<Result<Vec<Root>, _>>()
            .map_err(|_| "Invalid root")?;
        Self::live(
            session
                .get("id")
                .and_then(Value::as_str)
                .ok_or("Missing session ID")?,
            decode(session.get("runtime")),
            decode(session.pointer("/vc/kind")),
            decode(session.get("access")).ok_or("Missing access")?,
            rows,
        )
    }

    pub fn live(
        id: &str,
        runtime: Option<String>,
        vc: Option<String>,
        access: WorkerAccess,
        rows: Vec<Root>,
    ) -> Result<Self, &'static str> {
        let mut roots = BTreeMap::new();
        for row in rows {
            if roots.insert(row.name.clone(), row).is_some() {
                return Err("Duplicate root ID");
            }
        }
        validate_roots(&roots)?;
        Ok(Self {
            id: Some(id.into()),
            runtime,
            vc,
            access: Some(access),
            roots,
            ..Self::default()
        })
    }

    pub fn project_root(&self) -> Option<&str> {
        self.roots.get("project")?.path.to_str()
    }

    pub fn set_scope(&mut self, turn: u64, iter: u64, form: usize) {
        self.scope = Some(Position { turn, iter, form });
    }

    pub fn set_shells(&mut self, shells: Value) -> serde_json::Result<()> {
        self.shells = serde_json::from_value(shells)?;
        Ok(())
    }

    pub fn set_council(&mut self, group: String, pending: Vec<Value>) {
        self.council = Some(Council {
            default_group_id: Some(group),
            pending_replies: Some(pending),
        });
    }

    pub fn set_environment(&mut self, env: Value, digest: Value) -> serde_json::Result<()> {
        let clock = decode(env.pointer("/host/clock"));
        let mut environment: Environment = serde_json::from_value(env)?;
        environment.extensions = Some(serde_json::from_value(digest)?);
        self.env = Some(environment);
        self.clock = clock;
        Ok(())
    }

    pub fn set_agent(&mut self, interactive: bool, child: Option<&Value>) {
        let agent = self.agent.get_or_insert_with(|| Agent {
            role: Some("leader".into()),
            ..Agent::default()
        });
        agent.interactive = Some(interactive);
        if let Some(child) = child {
            agent.parent_id = decode(child.get("parent_id"));
            agent.leader_id = decode(child.get("leader_id"));
            agent.team_id = decode(child.get("team_id"));
            agent.iteration_budget = decode(child.get("iteration_budget"));
            agent.iterations_used = decode(child.get("iterations_used"));
            agent.status = decode(child.get("status"));
            agent.files = child.get("files").cloned();
            agent.budget_notice = agent
                .iteration_budget
                .zip(agent.iterations_used)
                .and_then(|(limit, used)| vis_gateway_core::agents::budget_notice(limit, used));
        }
    }

    pub fn runtime(self) -> Value {
        let mut out = Fields::new();
        let mut identity = Fields::new();
        if let Some(id) = self.id {
            identity.insert("id".into(), id.into());
        }
        if let Some(runtime) = self.runtime {
            identity.insert("runtime".into(), runtime.into());
        }
        if self.roots.contains_key("project") {
            identity.insert("root".into(), json!("project"));
        }
        out.insert("session".into(), Value::Object(identity));
        out.insert("filesystem".into(), json!(self.roots));
        let access = runtime_access(&self.access.unwrap_or_default(), self.roots);
        out.insert("access".into(), access);
        optional(&mut out, "scope", json!(self.scope));
        optional(&mut out, "agent", json!(self.agent));
        runtime_environment(
            &mut out,
            self.env.unwrap_or_default(),
            self.clock,
            self.vc.as_deref(),
        );
        optional(&mut out, "goal", json!(self.goal));
        if let Some(budget) = self.budget.filter(|b| !b.stale) {
            optional(
                &mut out,
                "budget",
                json!({
                    "input":budget.latest_measured_input_tokens,
                    "limit":budget.model_input_limit,"compress_at":budget.auto_compress_above
                }),
            );
        }
        if let Some(council) = self.council {
            optional(
                &mut out,
                "council",
                json!({
                    "group":council.default_group_id,"pending":council.pending_replies
                }),
            );
        }
        optional(&mut out, "symbols", Value::Object(self.symbols));
        optional(&mut out, "omitted_images", json!(self.omitted_images));
        let apps = self
            .apps
            .into_iter()
            .map(|app| (app.id, Value::Object(app.note)))
            .collect();
        out.insert("apps".into(), Value::Object(apps));
        out.insert("shells".into(), json!(self.shells));
        out.insert("extensions".into(), Value::Object(self.extensions));
        Value::Object(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::{load_fixture, validate_schema};

    #[test]
    fn automation_overrides_a_web_snapshot_for_one_turn() {
        let fields = serde_json::Map::from_iter([(
            "session_agent".into(),
            json!({"role":"leader","interactive":true}),
        )]);
        let mut context = SessionContext::from_snapshot(&fields);
        context.set_agent(false, None);
        assert_eq!(context.standing()["agent"]["interactive"], false);
        context.set_agent(true, None);
        assert_eq!(context.standing()["agent"]["interactive"], true);
    }

    #[test]
    fn worker_keeps_policy_and_clock_without_other_host_fields() -> Result<(), &'static str> {
        let session = json!({
            "id":"s","runtime":"example","vc":{"kind":"git"},
            "access":{"jailed":true,"network":{"enabled":false}}
        });
        let Value::Object(fields) = session else {
            return Err("Invalid test session");
        };
        let mut context = SessionContext::worker(fields, vec![])?;
        context
            .set_environment(json!({"host":{"clock":"now"}}), json!({}))
            .map_err(|_| "Invalid test environment")?;
        let view = context.runtime();
        assert_eq!(
            view.get("session"),
            Some(&json!({"id":"s","runtime":"example"}))
        );
        assert_eq!(view.pointer("/project/vc"), Some(&json!("git")));
        assert_eq!(view.get("environment"), Some(&json!({"clock":"now"})));
        assert_eq!(
            view.get("access"),
            Some(&json!({
                "jailed":true,"network":{"enabled":false},
                "filesystem":{},"changes_require":"reload"
            }))
        );
        Ok(())
    }

    #[test]
    fn only_live_context_can_supply_clock_and_grants() {
        let raw = json!({"session_env":{"host":{"os":"linux","clock":"old"}},
            "session_scope":{"turn":2,"iter":3,"next_form":4},
            "session_access":{"is_jailed":true,"filesystem":{"fake":"read-write"}}});
        let mut context = SessionContext::from_snapshot(raw.as_object().unwrap());
        let view = crate::context::session_view(raw.as_object().unwrap());
        assert_eq!(view["env"]["host"], json!({"os":"linux"}));
        assert_eq!(view["scope"], raw["session_scope"]);
        let saved = context.clone().runtime();
        assert!(saved["environment"].get("clock").is_none());
        assert_eq!(saved["access"]["filesystem"], json!({}));
        assert_eq!(saved["scope"], json!({"turn":2,"iter":3,"form":4}));
        context
            .set_environment(json!({"host":{"os":"linux","clock":"now"}}), json!({}))
            .unwrap();
        let public = context.public_update();
        assert_eq!(public["session_env"]["host"], json!({"os":"linux"}));
        assert_eq!(context.standing()["env"], public["session_env"]);
        assert_eq!(context.runtime()["environment"]["clock"], "now");
    }

    #[test]
    fn built_in_roots_cannot_grant_access() {
        let session = json!({"id":"s","access":{}});
        let row = json!({
            "name":"cache","path":std::env::temp_dir(),"source":"built-in","mode":"read-only"
        });
        assert!(SessionContext::worker(session.as_object().unwrap().clone(), vec![row]).is_err());
    }

    #[test]
    fn duplicate_paths_fail_even_with_distinct_granted_ids() {
        let session = json!({"id":"s","access":{"jailed":true}});
        let rows = ["a", "b"].map(|name| {
            json!({
                "name":name,"path":"/same","source":"declared","mode":"read-only"
            })
        });
        assert!(SessionContext::worker(session.as_object().unwrap().clone(), rows.into()).is_err());
    }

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
                let roots = wire["filesystem"].as_object().unwrap();
                let rows = roots
                    .iter()
                    .map(|(id, root)| {
                        let mut row = root.clone();
                        row["name"] = json!(id);
                        row["mode"] = wire["access"]["filesystem"][id].clone();
                        row
                    })
                    .collect();
                let session = json!({"id":"s","access":{}});
                assert!(
                    grants.keys().any(|id| !roots.contains_key(id))
                        || SessionContext::worker(session.as_object().unwrap().clone(), rows)
                            .is_err(),
                    "accepted {case}"
                );
            }
        }
        for path in ["/shells/p1", "/shells/_more"] {
            let mut wire = valid.clone();
            wire["shells"][path.rsplit('/').next().unwrap()] = json!({"log_path":"/private"});
            assert!(validate_schema("runtime-session", "session_context", &wire).is_err());
        }
    }
}
