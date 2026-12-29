//! Runtime projection. Grants only come from the live worker policy.
use super::{Council, DueReply, Fields, Position, SessionContext, Value, WorkerAccess, json};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::{
    agents::AgentStatus,
    context::{
        AccessChangesRequire, AppNote, AppNoteKind, Environment, OmittedImages, ProjectKind, Shell,
        VersionControlKind,
    },
    ids::{SessionId, TurnId},
    sessions::{GoalStatus, SessionAgent, SessionRole},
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

/// The session as code in a block sees it (`session_context` of `runtime-session.json`). A fact
/// that nobody knows is left out, and so is a part without a fact. The field order is the order on
/// the wire.
#[derive(Serialize)]
struct View {
    session: Identity,
    filesystem: BTreeMap<String, Root>,
    access: AccessView,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<Position>,
    #[serde(skip_serializing_if = "Option::is_none")]
    agent: Option<AgentView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    environment: Option<EnvironmentView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    project: Option<ProjectView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    goal: Option<GoalView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    budget: Option<BudgetView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    council: Option<Council>,
    #[serde(skip_serializing_if = "Option::is_none")]
    omitted_images: Option<OmittedImages>,
    /// The notes of the apps by their id, in the order of the snapshot.
    apps: Fields,
    shells: BTreeMap<String, Shell>,
    extensions: Fields,
}

/// Who the session is.
#[derive(Default, Serialize)]
pub(super) struct Identity {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) runtime: Option<String>,
    /// The id of the root where the session works.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) root: Option<&'static str>,
}

/// The worker policy with the grant of each root.
#[derive(Serialize)]
struct AccessView {
    #[serde(flatten)]
    policy: WorkerAccess,
    filesystem: BTreeMap<String, RootMode>,
    changes_require: AccessChangesRequire,
}

#[derive(Serialize)]
struct AgentView {
    role: SessionRole,
    interactive: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    parent_id: Option<SessionId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    leader_id: Option<SessionId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    team_id: Option<TurnId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    iterations_used: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<AgentStatus>,
}

#[derive(Default, PartialEq, Serialize)]
struct EnvironmentView {
    #[serde(skip_serializing_if = "Option::is_none")]
    os: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    shell: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    clock: Option<String>,
}

#[derive(Default, PartialEq, Serialize)]
struct ProjectView {
    #[serde(skip_serializing_if = "Option::is_none")]
    kind: Option<ProjectKind>,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    vc: Option<VersionControlKind>,
}

#[derive(Default, PartialEq, Serialize)]
struct GoalView {
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<GoalStatus>,
    #[serde(skip_serializing_if = "Option::is_none")]
    objective: Option<String>,
}

#[derive(Default, PartialEq, Serialize)]
struct BudgetView {
    #[serde(skip_serializing_if = "Option::is_none")]
    input: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    limit: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    compress_at: Option<u64>,
}

/// The note of one app. Its id is the key.
#[derive(Serialize)]
struct AppView {
    kind: AppNoteKind,
    title: Option<String>,
    agent_note: String,
}

/// A part of the view, unless it has no fact.
fn known<T: Default + PartialEq>(part: T) -> Option<T> {
    (part != T::default()).then_some(part)
}

fn access_view(policy: WorkerAccess, roots: &BTreeMap<String, Root>) -> AccessView {
    let grants = roots.iter();
    let grants = grants.filter_map(|(id, root)| Some((id.clone(), root.mode?)));
    AccessView {
        policy,
        filesystem: grants.collect(),
        changes_require: AccessChangesRequire::Reload,
    }
}

/// The session as code in a block sees it. The ID of a leader of itself says nothing.
fn agent_view(agent: SessionAgent) -> AgentView {
    let leader = Some(agent.leader_id).filter(|leader| *leader != agent.session_id);
    AgentView {
        role: agent.role,
        interactive: agent.interactive,
        parent_id: agent.parent_id,
        leader_id: leader,
        team_id: agent.team_id,
        iterations_used: agent.iterations_used,
        status: agent.status,
    }
}

fn app_view(app: AppNote) -> (String, Value) {
    let view = AppView {
        kind: app.kind,
        title: app.title,
        agent_note: app.agent_note,
    };
    (app.id, json!(view))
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

    pub fn set_council(&mut self, spaces: Vec<String>, pending: Vec<DueReply>) {
        self.council = Some(Council {
            space_ids: spaces,
            pending,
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
        let has_project = self.roots.contains_key("project");
        let (host, project) = self
            .env
            .map_or((None, None), |env| (Some(env.host), env.project));
        let (os, shell) = host.map_or((None, None), |host| (Some(host.os), host.shell));
        let (kind, language) = project.map_or((None, None), |project| {
            (Some(project.kind), project.primary_language)
        });
        // A fold made a stale budget wrong.
        let budget = self.budget.filter(|budget| budget.stale != Some(true));
        json!(View {
            session: Identity {
                id: self.id,
                runtime: self.runtime,
                root: has_project.then_some("project"),
            },
            access: access_view(self.access.unwrap_or_default(), &self.roots),
            filesystem: self.roots,
            scope: self.scope,
            agent: self.agent.map(agent_view),
            environment: known(EnvironmentView {
                os,
                shell,
                clock: self.clock,
            }),
            project: known(ProjectView {
                kind,
                language,
                vc: self.vc,
            }),
            goal: known(GoalView {
                status: self.goal_status,
                objective: self.goal_objective,
            }),
            budget: budget.and_then(|budget| {
                known(BudgetView {
                    input: budget.latest_measured_input_tokens,
                    limit: budget.model_input_limit,
                    compress_at: budget.auto_compress_above,
                })
            }),
            council: self.council,
            omitted_images: self.omitted_images,
            apps: self.apps.into_iter().map(app_view).collect(),
            shells: self.shells,
            extensions: self.extensions,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::context::Snapshot;
    use vis_contract::context::{Access, Host, Position as Place};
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
        let network = json!({
            "allowed_domains":["example.org"],"denied_domains":[],"exclude_domains":[],
            "allow_private":false,"inbound_ports":[8080],
            "rules":[{"host":"example.org","methods":["GET"],"ports":[443],
                "allow":[{"method":"POST","path":null}]}]
        });
        let access = json!({"jailed":true,"network":network});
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
                "jailed":true,"network":network,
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
