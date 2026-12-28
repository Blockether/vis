//! Runtime projection. Grants only come from the live worker policy.
use super::{Council, Fields, Position, SessionContext, Value, WorkerAccess, json};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::{
    context::{Environment, Shell, VersionControlKind},
    sessions::{SessionAgent, SessionRole},
};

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
    env: Option<Environment>,
    clock: Option<&str>,
    vc: Option<VersionControlKind>,
) {
    let (host, project) = env.map_or((None, None), |env| (Some(env.host), env.project));
    let (os, shell) = host.map_or((None, None), |host| (Some(host.os), host.shell));
    optional(
        out,
        "environment",
        json!({"os":os,"shell":shell,"clock":clock}),
    );
    let (kind, language) = project.map_or((None, None), |project| {
        (Some(project.kind), project.primary_language)
    });
    optional(
        out,
        "project",
        json!({"kind":kind,"language":language,"vc":vc}),
    );
}

/// The session as code in a block sees it. The ID of a leader of itself says nothing.
fn runtime_agent(agent: SessionAgent) -> Value {
    let leader = Some(agent.leader_id).filter(|leader| *leader != agent.session_id);
    json!({
        "role":agent.role,"interactive":agent.interactive,
        "parent_id":agent.parent_id,"leader_id":leader,"team_id":agent.team_id,
        "iterations_used":agent.iterations_used,"status":agent.status
    })
}

impl SessionContext {
    pub fn live(
        id: &str,
        runtime: Option<String>,
        vc: Option<VersionControlKind>,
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

    pub fn set_scope(&mut self, turn: u64, iter: u64, form: u64) {
        self.scope = Some(Position { turn, iter, form });
    }

    pub fn set_shells(&mut self, shells: BTreeMap<String, Shell>) {
        self.shells = shells;
    }

    pub fn set_council(&mut self, spaces: Vec<String>, pending: Vec<Value>) {
        self.council = Some(Council {
            space_ids: spaces,
            pending_replies: pending,
        });
    }

    pub fn set_environment(&mut self, env: Environment, clock: String) {
        self.env = Some(env);
        self.clock = Some(clock);
    }

    pub fn set_agent(&mut self, interactive: bool, child: Option<&vis_contract::agents::Agent>) {
        let id = self.id.as_deref().unwrap_or_default();
        let agent = self.agent.get_or_insert_with(|| {
            SessionAgent::new(SessionRole::Leader, id.into(), id.into(), interactive)
        });
        agent.interactive = interactive;
        if let Some(child) = child {
            agent.parent_id = Some(child.parent_id.clone());
            agent.leader_id.clone_from(&child.leader_id);
            agent.team_id = Some(child.team_id.clone());
            agent.iterations_used = Some(child.iterations_used);
            agent.status = Some(child.status);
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
        optional(&mut out, "agent", json!(self.agent.map(runtime_agent)));
        runtime_environment(&mut out, self.env, self.clock.as_deref(), self.vc);
        optional(
            &mut out,
            "goal",
            json!({"status":self.goal_status,"objective":self.goal_objective}),
        );
        if let Some(budget) = self.budget.filter(|budget| budget.stale != Some(true)) {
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
                    "space_ids":council.space_ids,"pending":council.pending_replies
                }),
            );
        }
        optional(&mut out, "omitted_images", json!(self.omitted_images));
        let apps = self
            .apps
            .into_iter()
            .map(|app| {
                let note = json!({
                    "kind":app.kind,"title":app.title,"agent_note":app.agent_note
                });
                (app.id, note)
            })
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
    use crate::context::Snapshot;
    use vis_contract::context::{Access, AccessChangesRequire, Host, Position as Place};
    use vis_testkit::{load_fixture, validate_schema};

    fn worker(access: Value, rows: Vec<Value>) -> Result<SessionContext, &'static str> {
        let rows = rows
            .into_iter()
            .map(serde_json::from_value)
            .collect::<Result<_, _>>()
            .map_err(|_| "Invalid root")?;
        let access = serde_json::from_value(access).map_err(|_| "Invalid access")?;
        let vc = Some(VersionControlKind::Git);
        SessionContext::live("s", Some("example".into()), vc, access, rows)
    }

    fn snapshot() -> Snapshot {
        let scope = Place {
            turn: 2,
            iter: 3,
            next_form: 4,
        };
        let agent = SessionAgent::new(SessionRole::Leader, "s".into(), "s".into(), true);
        Snapshot::new("s".into(), 2, scope, agent, None, vec![], BTreeMap::new())
    }

    fn linux() -> Environment {
        Environment::new(Host::new("linux".into()))
    }

    #[test]
    fn automation_overrides_a_web_snapshot_for_one_turn() {
        let mut context = SessionContext::from_snapshot(snapshot());
        for interactive in [false, true] {
            context.set_agent(interactive, None);
            assert_eq!(
                context.clone().runtime()["agent"],
                json!({"role":"leader","interactive":interactive})
            );
        }
    }

    #[test]
    fn worker_keeps_policy_and_clock_without_other_host_fields() -> Result<(), &'static str> {
        let access = json!({"jailed":true,"network":{"enabled":false}});
        let mut context = worker(access, vec![])?;
        context.set_environment(linux(), "now".into());
        let view = context.runtime();
        assert_eq!(
            view.get("session"),
            Some(&json!({"id":"s","runtime":"example"}))
        );
        assert_eq!(view.pointer("/project/vc"), Some(&json!("git")));
        assert_eq!(
            view.get("environment"),
            Some(&json!({"os":"linux","clock":"now"}))
        );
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
    fn only_a_live_context_has_a_clock_and_grants() {
        let mut saved = snapshot();
        saved.session_env = Some(linux());
        saved.session_access = Some(Access {
            is_jailed: true,
            changes_require: AccessChangesRequire::Reload,
        });
        let mut context = SessionContext::from_snapshot(saved.clone());
        let view = context.clone().runtime();
        assert!(view["environment"].get("clock").is_none());
        assert_eq!(view["access"]["filesystem"], json!({}));
        assert_eq!(view["scope"], json!({"turn":2,"iter":3,"form":4}));
        context.set_environment(linux(), "now".into());
        let public = context.public_facts();
        assert_eq!(public.env, saved.session_env);
        assert_eq!(public.access, saved.session_access);
        assert_eq!(context.runtime()["environment"]["clock"], "now");
    }

    #[test]
    fn built_in_roots_cannot_grant_access() {
        let row = json!({
            "name":"cache","path":std::env::temp_dir(),"source":"built-in","mode":"read-only"
        });
        assert!(worker(json!({}), vec![row]).is_err());
    }

    #[test]
    fn duplicate_paths_fail_even_with_distinct_granted_ids() {
        let rows = ["a", "b"].map(|name| {
            json!({
                "name":name,"path":"/same","source":"declared","mode":"read-only"
            })
        });
        assert!(worker(json!({"jailed":true}), rows.into()).is_err());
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
                assert!(
                    grants.keys().any(|id| !roots.contains_key(id))
                        || worker(json!({}), rows).is_err(),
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
