//! Scoped session and group writes for the navigator.

use crate::cli::Launch;
use serde_json::{Value, json};
use std::sync::atomic::{AtomicU64, Ordering};
use vis_tui_wire::{
    Client, Error,
    model::SessionCreateRequest,
    navigator::{Mutation, Query, SessionWindow},
};

pub(crate) fn create_request(
    launch: &Launch,
    root: Option<String>,
    group: Option<String>,
    key: String,
) -> SessionCreateRequest {
    SessionCreateRequest {
        channel: Some("tui".into()),
        root: root.or_else(|| {
            std::env::current_dir()
                .ok()
                .map(|path| path.to_string_lossy().into_owned())
        }),
        group_id: group,
        runtime_id: launch.runtime_id.clone(),
        sources: launch.sources.clone(),
        extensions: launch.extensions.clone(),
        tools: launch.tools.clone(),
        idempotency_key: Some(key),
        ..SessionCreateRequest::default()
    }
}

pub struct Create {
    pub launch: Launch,
    pub root: Option<String>,
    pub project: Option<String>,
    pub group: Option<String>,
}

impl Create {
    fn request(&self, key: String) -> SessionCreateRequest {
        create_request(&self.launch, self.root.clone(), self.group.clone(), key)
    }

    pub async fn run(self, client: &Client) -> Result<Value, Error> {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let key = format!(
            "tui:{}-{}-{}",
            std::process::id(),
            crate::clock::wall_ms(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        );
        let body = self.request(key);
        let mut created = client.create_session_resuming(&body).await?;
        let id = created["id"].as_str().ok_or(Error::Decode)?.to_owned();
        if self.group.is_none()
            && let Some(project) = &self.project
        {
            client
                .navigator_mutation(&Mutation::EditSession {
                    id,
                    edit: json!({"project_id": project}),
                })
                .await?;
        }
        if created["project_id"].is_null() {
            created["project_id"] = json!(self.project);
        }
        Ok(created)
    }
}

pub async fn pick_project(client: &Client, project: &str) -> Result<Option<String>, Error> {
    let page = client
        .navigator_query(&Query::Sessions(SessionWindow {
            limit: 1,
            project: Some(project.into()),
            grouped: true,
            shelf_limit: Some(1),
            group_limit: Some(1),
            ..SessionWindow::default()
        }))
        .await?;
    Ok(["sessions", "grouped"]
        .iter()
        .find_map(|&key| page[key].get(0)?.get("id")?.as_str().map(str::to_owned)))
}

pub enum GroupDestination {
    Existing(Option<String>),
    New(Mutation),
}

pub struct MoveSessions {
    pub project: String,
    pub sessions: Vec<String>,
    pub destination: GroupDestination,
}

pub struct MoveReport {
    pub moved: Vec<String>,
    pub failed: usize,
    pub grouped: bool,
}

impl MoveSessions {
    pub async fn run(self, client: &Client) -> Result<MoveReport, Error> {
        let group = match self.destination {
            GroupDestination::Existing(group) => group,
            GroupDestination::New(mutation) => {
                let group = client.navigator_mutation(&mutation).await?;
                Some(group["id"].as_str().ok_or(Error::Decode)?.into())
            }
        };
        let mut report = MoveReport {
            moved: Vec::new(),
            failed: 0,
            grouped: group.is_some(),
        };
        for id in self.sessions {
            let mutation = Mutation::AssignGroup {
                id: id.clone(),
                group: group.clone(),
            };
            if client.navigator_mutation(&mutation).await.is_ok() {
                report.moved.push(id);
            } else {
                report.failed += 1;
            }
        }
        Ok(report)
    }
}

pub async fn create_and_move(
    client: &Client,
    create: &Mutation,
    sessions: Vec<String>,
) -> Result<Value, Error> {
    let group = client.navigator_mutation(create).await?;
    let id = group["id"].as_str().ok_or(Error::Decode)?;
    let mut failures = 0;
    let count = sessions.len();
    for session in sessions {
        if client
            .navigator_mutation(&Mutation::AssignGroup {
                id: session,
                group: Some(id.into()),
            })
            .await
            .is_err()
        {
            failures += 1;
        }
    }
    if failures > 0 {
        return Err(Error::Http(format!(
            "Could not move {failures} of {count} sessions"
        )));
    }
    Ok(group)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scoped_create_preserves_launch_options_and_group() {
        let create = Create {
            launch: Launch {
                runtime_id: Some("babashka".into()),
                sources: Some(vec![]),
                tools: Some(vec!["time".into()]),
                ..Launch::default()
            },
            root: Some("/tmp/project".into()),
            project: Some("project".into()),
            group: Some("group".into()),
        };
        assert_eq!(
            serde_json::to_value(create.request("key".into())).unwrap(),
            json!({
                "channel": "tui", "idempotency_key": "key", "runtime_id": "babashka",
                "sources": [], "tools": ["time"], "root": "/tmp/project", "group_id": "group"
            })
        );
    }
}
