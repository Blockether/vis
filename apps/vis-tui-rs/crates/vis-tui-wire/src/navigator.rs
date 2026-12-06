//! Project and session inventory routes and file transfers.

use reqwest::{Method, RequestBuilder};
use serde_json::{Value, json};
use std::time::Duration;

use crate::{Client, Error, client::encoded};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExportFormat {
    Html,
    Markdown,
    Atif,
    Snapshot,
}

impl ExportFormat {
    fn route(self) -> &'static str {
        match self {
            Self::Html => "transcript.html",
            Self::Markdown => "transcript.md",
            Self::Atif => "trajectory.json",
            Self::Snapshot => "snapshot",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SessionWindow {
    pub limit: usize,
    pub project: Option<String>,
    pub root: Option<String>,
    pub group_id: Option<String>,
    pub dirty: Vec<String>,
    pub ids: Vec<String>,
    pub after: Option<String>,
    pub grouped: bool,
    pub shelf_limit: Option<usize>,
    pub group_limit: Option<usize>,
    pub group_offset: Option<usize>,
    pub archived: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SessionSearch {
    pub query: String,
    pub limit: usize,
    pub after: Option<String>,
    pub project: Option<String>,
    pub root: Option<String>,
    pub groups: Option<Vec<String>>,
    pub dirty: Vec<String>,
    pub include_archived: bool,
    pub only_archived: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Query {
    Projects {
        catalog: bool,
    },
    Overview {
        dirty: Vec<String>,
    },
    Sessions(SessionWindow),
    Search(SessionSearch),
    GroupChoices {
        project: String,
    },
    Groups {
        project: String,
        archived: bool,
        limit: Option<usize>,
        offset: usize,
    },
    Browse {
        path: String,
    },
    Inspect {
        session: String,
    },
    ForkPoints {
        session: String,
    },
    Usage {
        session: String,
    },
    Recent {
        session: String,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum Mutation {
    CreateProject {
        name: String,
        root: String,
    },
    EnsureProject {
        root: String,
        name: Option<String>,
    },
    ReorderProjectSessions {
        id: String,
        ordered_ids: Vec<String>,
    },
    EditProject {
        id: String,
        edit: Value,
    },
    DeleteProject {
        id: String,
        recursive: bool,
    },
    CreateGroup {
        project: String,
        root: String,
        name: String,
        color: Option<String>,
    },
    EditGroup {
        id: String,
        edit: Value,
    },
    DeleteGroup {
        id: String,
        delete_sessions: bool,
    },
    EditSession {
        id: String,
        edit: Value,
    },
    AssignGroup {
        id: String,
        group: Option<String>,
    },
    DeleteSession {
        id: String,
    },
    ForkSession {
        id: String,
        through: Option<String>,
    },
    CreateDirectory {
        path: String,
        name: String,
    },
}

const READ_TIMEOUT: Duration = crate::client::READ_WAIT;
const WRITE_TIMEOUT: Duration = Duration::from_secs(120);

fn param(req: RequestBuilder, name: &str, values: &[String]) -> RequestBuilder {
    if values.is_empty() {
        req
    } else {
        req.query(&[(name, values.join(","))])
    }
}

fn optional<T: serde::Serialize>(
    req: RequestBuilder,
    name: &str,
    value: Option<T>,
) -> RequestBuilder {
    match value {
        Some(value) => req.query(&[(name, value)]),
        None => req,
    }
}

fn path(kind: &str, id: &str, tail: &str) -> String {
    format!("/v1/{kind}/{}{tail}", encoded(id))
}

impl Client {
    async fn navigator_json(&self, req: RequestBuilder, timeout: Duration) -> Result<Value, Error> {
        let response = self
            .send(req.header("Accept", "application/json").timeout(timeout))
            .await?;
        if response.status() == reqwest::StatusCode::NO_CONTENT {
            Ok(Value::Null)
        } else {
            let bytes = response.bytes().await.map_err(|_| Error::Decode)?;
            if bytes.is_empty() {
                Ok(Value::Null)
            } else {
                serde_json::from_slice(&bytes).map_err(|_| Error::Decode)
            }
        }
    }

    pub async fn navigator_query(&self, query: &Query) -> Result<Value, Error> {
        let get = |path| self.request(Method::GET, path);
        let req = match query {
            Query::Projects { catalog } => {
                let req = get("/v1/projects");
                if *catalog {
                    req.query(&[("archived", "include"), ("include", "groups")])
                } else {
                    req
                }
            }
            Query::Overview { dirty } => param(get("/v1/projects/overview"), "dirty", dirty),
            Query::Sessions(q) => {
                let req = get("/v1/sessions").query(&[("limit", q.limit)]);
                let req = optional(req, "after", q.after.as_deref());
                let req = optional(req, "project_id", q.project.as_deref());
                let req = optional(req, "root", q.root.as_deref());
                let req = optional(req, "group_id", q.group_id.as_deref());
                let req = optional(req, "shelf_limit", q.shelf_limit);
                let req = optional(req, "group_limit", q.group_limit);
                let req = optional(req, "group_offset", q.group_offset);
                let req = optional(req, "grouped", q.grouped.then_some("aside"));
                let req = optional(
                    req,
                    "archived",
                    Some(if q.archived { "only" } else { "exclude" }),
                );
                param(param(req, "dirty", &q.dirty), "ids", &q.ids)
            }
            Query::Search(q) => {
                let req = get("/v1/sessions/actions/search")
                    .query(&[("q", q.query.trim())])
                    .query(&[("limit", q.limit)]);
                let req = optional(req, "after", q.after.as_deref());
                let req = optional(req, "project_id", q.project.as_deref());
                let req = optional(req, "root", q.root.as_deref());
                let req = optional(
                    req,
                    "archived",
                    if q.only_archived {
                        Some("only")
                    } else if q.include_archived {
                        Some("include")
                    } else {
                        None
                    },
                );
                let req = optional(req, "group_ids", q.groups.as_ref().map(|ids| ids.join(",")));
                param(req, "dirty", &q.dirty)
            }
            Query::GroupChoices { project } => {
                get("/v1/session-groups").query(&[("project", project)])
            }
            Query::Groups {
                project,
                archived,
                limit,
                offset,
            } => {
                let req = get("/v1/session-groups").query(&[("project", project)]);
                let req = optional(
                    req,
                    "archived",
                    Some(if *archived { "only" } else { "exclude" }),
                );
                let req = optional(req, "limit", *limit);
                optional(req, "offset", (*offset > 0).then_some(*offset))
            }
            Query::Browse { path } => get("/v1/fs").query(&[("path", path)]),
            Query::Inspect { session } => get(&path("sessions", session, "")),
            Query::ForkPoints { session } => get(&path("sessions", session, "/forks")),
            Query::Usage { session } => get(&path("sessions", session, "/usage")),
            Query::Recent { session } => get(&path("sessions", session, "/forks")),
        };
        if matches!(
            query,
            Query::Overview { .. } | Query::Sessions(_) | Query::Groups { .. }
        ) {
            self.revalidated_json(req, READ_TIMEOUT).await
        } else {
            self.navigator_json(req, READ_TIMEOUT).await
        }
    }

    /// Move one saved session within its project's authoritative manual order.
    /// A failed read or a move at either edge has no visible result. The write
    /// is best effort once a move is found, as in the session picker.
    pub async fn reorder_project_session(&self, session: &str, delta: isize) -> bool {
        let Ok(soul) = self
            .navigator_query(&Query::Inspect {
                session: session.into(),
            })
            .await
        else {
            return false;
        };
        let Some(id) = soul["project_id"].as_str() else {
            return false;
        };
        let request = self
            .request(Method::GET, "/v1/sessions")
            .query(&[("project_id", id)]);
        let Ok(body) = self.navigator_json(request, READ_TIMEOUT).await else {
            return false;
        };
        let mut rows: Vec<_> = body["sessions"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|row| {
                Some((
                    row["id"].as_str()?,
                    row["project_position"].as_i64().unwrap_or(i64::MAX),
                ))
            })
            .collect();
        rows.sort_by_key(|(_, position)| *position);
        let Some(index) = rows.iter().position(|(id, _)| *id == session) else {
            return false;
        };
        let Some(other) = index.checked_add_signed(delta) else {
            return false;
        };
        if other >= rows.len() || other == index {
            return false;
        }
        rows.swap(index, other);
        let mutation = Mutation::ReorderProjectSessions {
            id: id.into(),
            ordered_ids: rows.into_iter().map(|(id, _)| id.into()).collect(),
        };
        let _ = self.navigator_mutation(&mutation).await;
        true
    }

    pub async fn navigator_mutation(&self, mutation: &Mutation) -> Result<Value, Error> {
        let req = match mutation {
            Mutation::CreateProject { name, root } => self
                .request(Method::POST, "/v1/projects")
                .json(&json!({"name": name, "root": root})),
            Mutation::EnsureProject { root, name } => {
                let mut body = json!({"root": root});
                if let Some(name) = name.as_ref().filter(|s| !s.is_empty()) {
                    body["name"] = json!(name);
                }
                self.request(Method::POST, "/v1/projects/actions/ensure")
                    .json(&body)
            }
            Mutation::ReorderProjectSessions { id, ordered_ids } => self
                .request(Method::PATCH, &path("projects", id, "/sessions"))
                .json(&json!({"order": ordered_ids})),
            Mutation::EditProject { id, edit } => self
                .request(Method::PATCH, &path("projects", id, ""))
                .json(edit),
            Mutation::DeleteProject { id, recursive } => optional(
                self.request(Method::DELETE, &path("projects", id, "")),
                "is_recursive",
                recursive.then_some(true),
            ),
            Mutation::CreateGroup {
                project,
                root,
                name,
                color,
            } => {
                let mut body = json!({"name": name});
                if !project.is_empty() {
                    body["project_id"] = project.clone().into();
                } else if !root.is_empty() {
                    body["root"] = root.clone().into();
                }
                if let Some(color) = color {
                    body["color"] = color.clone().into();
                }
                self.request(Method::POST, "/v1/session-groups").json(&body)
            }
            Mutation::EditGroup { id, edit } => self
                .request(Method::PATCH, &path("session-groups", id, ""))
                .json(edit),
            Mutation::DeleteGroup {
                id,
                delete_sessions,
            } => {
                let req = self.request(Method::DELETE, &path("session-groups", id, ""));
                if *delete_sessions {
                    req.query(&[("sessions", "delete")])
                } else {
                    req
                }
            }
            Mutation::EditSession { id, edit } => self
                .request(Method::PATCH, &path("sessions", id, ""))
                .json(edit),
            Mutation::AssignGroup { id, group } => self
                .request(Method::PUT, &path("sessions", id, "/group"))
                .json(&json!({"group_id": group})),
            Mutation::DeleteSession { id } => {
                self.request(Method::DELETE, &path("sessions", id, ""))
            }
            Mutation::ForkSession { id, through } => self
                .request(Method::POST, &path("sessions", id, "/forks"))
                .json(
                    &through
                        .as_ref()
                        .map_or_else(|| json!({}), |id| json!({"through_turn_id": id})),
                ),
            Mutation::CreateDirectory { path, name } => self
                .request(Method::POST, "/v1/fs/actions/mkdir")
                .json(&json!({"path": path, "name": name})),
        };
        self.navigator_json(req, WRITE_TIMEOUT).await
    }

    pub async fn navigator_groups_including_archived(&self, project: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, "/v1/session-groups")
            .query(&[("project", project), ("archived", "include")]);
        self.navigator_json(req, READ_TIMEOUT).await
    }

    pub async fn navigator_export(
        &self,
        session: &str,
        format: ExportFormat,
    ) -> Result<Vec<u8>, Error> {
        let suffix = format!("/{}", format.route());
        let req = self
            .request(Method::GET, &path("sessions", session, &suffix))
            .timeout(WRITE_TIMEOUT);
        let bytes = self
            .send(req)
            .await?
            .bytes()
            .await
            .map_err(|_| Error::Decode)?;
        Ok(bytes.to_vec())
    }

    pub async fn navigator_import(
        &self,
        root: Option<&str>,
        group: Option<&str>,
        key: Option<&str>,
        file: tokio::fs::File,
    ) -> Result<Value, Error> {
        let body = reqwest::Body::wrap_stream(tokio_util::io::ReaderStream::new(file));
        let req = self
            .request(Method::POST, "/v1/sessions/actions/import")
            .header("Content-Type", "application/octet-stream")
            .body(body);
        self.navigator_json(
            optional(
                optional(optional(req, "root", root), "group_id", group),
                "key",
                key,
            ),
            WRITE_TIMEOUT,
        )
        .await
    }
}
