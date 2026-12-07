//! Export a session from the generation 27 database, without a native host.
use super::{SqliteStore, statement};
use crate::ports::BrowserClock;
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::{
    etag::sha256_hex,
    storage::{StoredValue as S, base64_decode},
};
use vis_core::{
    ApiError,
    ports::Clock,
    services::{ApiFuture, SnapshotImport, Snapshots},
    snapshot::{
        self, Redact,
        trajectory::{Budget, Parent, Trajectory, add_children},
    },
    store::{SessionFacts, Store, TranscriptAttachments, TranscriptQuery},
};

mod restore;

const LIMIT: usize = 16 * 1024 * 1024;
type Fields = BTreeMap<String, S>;

pub(crate) struct Export(pub SqliteStore, pub Vec<String>);

fn map(entries: impl IntoIterator<Item = (impl Into<String>, S)>) -> S {
    S::Map(
        entries
            .into_iter()
            .map(|(key, value)| (S::Keyword(None, key.into()), value))
            .collect(),
    )
}

fn incomplete(text: &'static str) -> ApiError {
    ApiError::new(409, "session/snapshot-incomplete", text).public(text)
}

fn damaged() -> ApiError {
    incomplete("A saved record is not readable")
}

fn decode(value: Value) -> Option<Fields> {
    let Value::Object(fields) = value else {
        return None;
    };
    fields
        .into_iter()
        .map(|(key, value)| {
            Some((
                key,
                match value {
                    Value::Null => S::Null,
                    Value::String(s) => S::String(s),
                    Value::Number(n) => match n.as_i64() {
                        Some(n) => S::Integer(n),
                        None => S::F64(n.as_f64()?.to_bits()),
                    },
                    Value::Object(o) if o.get("$vis")?.as_str()? == "bytes" => {
                        S::Bytes(base64_decode(o.get("value")?.as_str()?)?)
                    }
                    Value::Object(o) if o.get("$vis")?.as_str()? == "integer" => {
                        S::Integer(o.get("value")?.as_str()?.parse().ok()?)
                    }
                    _ => return None,
                },
            ))
        })
        .collect()
}

fn rows(result: &mut Value, index: usize) -> Result<Vec<Fields>, ApiError> {
    let Value::Array(rows) = result[index].take() else {
        return Err(damaged());
    };
    rows.into_iter()
        .map(|row| decode(row).ok_or_else(damaged))
        .collect()
}

fn field<'a>(row: &'a Fields, key: &str) -> Option<&'a str> {
    match row.get(key)? {
        S::String(value) => Some(value),
        _ => None,
    }
}

fn by(rows: Vec<Fields>, key: &str) -> Result<BTreeMap<String, Vec<Fields>>, ApiError> {
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for row in rows {
        let id = field(&row, key).ok_or_else(damaged)?.to_owned();
        groups.entry(id).or_default().push(row);
    }
    Ok(groups)
}

const OWNED: &str = "WITH owned AS (SELECT q.id FROM session_turn_soul q JOIN session_state s
    ON q.session_state_id=s.id WHERE s.session_soul_id=?1)";
const ATTEMPTS: &str = "attempts AS (SELECT (SELECT r.id FROM session_turn_state r
    WHERE r.session_turn_soul_id=q.id ORDER BY r.version DESC LIMIT 1) AS id FROM owned q)";

async fn read(store: &SqliteStore, id: &str, limit: usize) -> Result<Option<S>, ApiError> {
    let statements = [
        "SELECT * FROM session_soul WHERE id=?1".into(),
        "SELECT * FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1".into(),
        "SELECT setting_id,value FROM session_setting WHERE owner_id=?1 ORDER BY setting_id".into(),
        "SELECT q.* FROM session_turn_soul q JOIN session_state s ON q.session_state_id=s.id WHERE s.session_soul_id=?1 ORDER BY s.version,q.position".into(),
        format!("{OWNED},{ATTEMPTS} SELECT r.* FROM attempts a JOIN session_turn_state r ON a.id=r.id"),
        format!("{OWNED},{ATTEMPTS} SELECT i.* FROM attempts a JOIN session_turn_iteration i ON i.session_turn_state_id=a.id ORDER BY i.position"),
        format!("{OWNED} SELECT a.* FROM owned q JOIN session_attachment a ON a.session_turn_soul_id=q.id ORDER BY a.position,a.id"),
        "SELECT EXISTS(SELECT 1 FROM session_agent WHERE leader_id=?1 OR session_id=?1) AS agent,
            EXISTS(SELECT 1 FROM activity_history WHERE session_soul_id=?1) AS activity".into(),
    ].map(|sql| statement(&sql,json!([id])));
    let mut result = store
        .rpc(json!({"op":"snapshot","statements":statements}))
        .await?;
    if result == "snapshot-too-large" {
        let message = "The session snapshot exceeds the browser store limit";
        return Err(ApiError::new(413, "session/snapshot-too-large", message).public(message));
    }
    let Some(soul) = rows(&mut result, 0)?.pop() else {
        return Ok(None);
    };
    let Some(mut state) = rows(&mut result, 1)?.pop() else {
        return Ok(None);
    };
    if result[7][0]["agent"] == 1 {
        return Err(incomplete(
            "A managed session tree is not available for snapshot export.",
        ));
    }
    if result[7][0]["activity"] == 1 {
        return Err(incomplete(
            "Activity history is not available for snapshot export.",
        ));
    }
    for key in [
        "prompt_cache_state",
        "prompt_cache_expires_at",
        "workspace_id",
    ] {
        state.remove(key);
    }
    let settings = S::Vector(rows(&mut result, 2)?.into_iter().map(map).collect());
    let mut attempts = by(rows(&mut result, 4)?, "session_turn_soul_id")?;
    let mut steps = by(rows(&mut result, 5)?, "session_turn_state_id")?;
    let mut attachments = by(rows(&mut result, 6)?, "session_turn_soul_id")?;
    let mut turns = Vec::new();
    let mut blobs = BTreeMap::new();
    let mut remaining = limit;
    for turn in rows(&mut result, 3)? {
        if field(&turn, "request_kind") == Some("council") {
            return Err(incomplete(
                "Council history is not available for snapshot export.",
            ));
        }
        let id = field(&turn, "id").ok_or_else(damaged)?;
        let attempt = attempts.remove(id).and_then(|mut rows| rows.pop());
        let iterations = attempt
            .as_ref()
            .and_then(|row| field(row, "id"))
            .and_then(|id| steps.remove(id))
            .unwrap_or_default();
        let mut files = Vec::new();
        for mut row in attachments.remove(id).unwrap_or_default() {
            let raw = match row.get("bytes") {
                Some(S::Bytes(v)) => Some(v.as_slice()),
                _ => None,
            };
            let raw = vis_codec::attachment::unpack(raw, field(&row, "storage_codec"), remaining)
                .ok()
                .flatten()
                .ok_or_else(|| incomplete("An attachment payload is not readable"))?
                .into_owned();
            let hash = sha256_hex(&raw);
            remaining = remaining
                .checked_sub(raw.len())
                .ok_or_else(|| incomplete("An attachment payload is not readable"))?;
            blobs.entry(hash.clone()).or_insert(S::Bytes(raw));
            row.insert("bytes_sha256".into(), S::String(hash));
            row.insert("bytes".into(), S::Null);
            row.insert("storage_uri".into(), S::Null);
            row.insert("storage_codec".into(), S::String("raw".into()));
            files.push(map(row));
        }
        turns.push(map([
            ("soul", map(turn)),
            ("state", attempt.map_or(S::Null, map)),
            (
                "iterations",
                S::Vector(iterations.into_iter().map(map).collect()),
            ),
            ("attachments", S::Vector(files)),
            ("council-later-entry-ids", S::Vector(vec![])),
        ]));
    }
    let session = map([
        ("soul", map(soul)),
        ("state", map(state)),
        ("parent-id", S::Null),
        ("settings", settings),
        ("agent", S::Null),
        ("turns", S::Vector(turns)),
        ("histories", S::Map(vec![])),
    ]);
    Ok(Some(map([
        ("root-id", S::String(id.into())),
        ("sessions", S::Vector(vec![session])),
        (
            "council",
            map([("entries", S::Vector(vec![])), ("pings", S::Vector(vec![]))]),
        ),
        (
            "blobs",
            S::Map(
                blobs
                    .into_iter()
                    .map(|(hash, data)| (S::String(hash), data))
                    .collect(),
            ),
        ),
    ])))
}

struct History<'a> {
    store: &'a SqliteStore,
    version: &'a str,
    budget: Budget,
    agents: BTreeMap<String, Vec<Value>>,
    seen: BTreeSet<String>,
}

impl History<'_> {
    fn document<'a>(
        &'a mut self,
        facts: SessionFacts,
        agent: Option<Value>,
        depth: usize,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if depth > 12 || self.seen.len() >= 128 {
                let message = "The session tree is too large.";
                return Err(
                    ApiError::new(413, "session/snapshot-too-large", message).public(message)
                );
            }
            let session = &facts.session;
            let id = &session.id;
            self.seen.insert(id.clone());
            let mut trajectory = Trajectory::new(session);
            let mut offset = 0;
            loop {
                let page = self
                    .store
                    .transcript(
                        id.clone(),
                        TranscriptQuery {
                            offset: Some(offset),
                            limit: Some(16),
                            attachments: TranscriptAttachments::Descriptors,
                        },
                    )
                    .await?;
                if page.rows.is_empty() {
                    break;
                }
                offset += page.rows.len() as i64;
                for row in page.rows {
                    trajectory.turn(&mut self.budget, &row.fields, &row.iterations)?;
                }
                if offset >= page.total {
                    break;
                }
            }
            let parent = agent.as_ref().and_then(|row| {
                Some(Parent {
                    id: row["parent_id"].as_str()?,
                    task: row["task"].as_str().unwrap_or_default(),
                    depth,
                })
            });
            let mut row = trajectory.finish(
                &mut self.budget,
                self.version,
                facts.workspace.as_ref().map(|w| w.root.as_str()),
                parent,
            )?;
            let mut children = Vec::new();
            for agent in self.agents.remove(id).unwrap_or_default() {
                let Some(child) = agent["session_id"].as_str() else {
                    return Err(damaged());
                };
                if !self.seen.contains(child)
                    && let Some(facts) = self.store.session_get(child.into()).await?
                {
                    children.push(self.document(facts, Some(agent), depth + 1).await?);
                }
            }
            add_children(&mut row, children);
            Ok(row)
        })
    }
}

impl Snapshots for Export {
    fn trajectory(
        &self,
        id: String,
        version: String,
        token: String,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            let Some(facts) = self.0.session_get(id.clone()).await? else {
                return Ok(None);
            };
            let agent = self.0.agent_get(id.clone()).await?;
            let leader = agent
                .as_ref()
                .and_then(|a| a["leader_id"].as_str())
                .unwrap_or(&id);
            let mut agents = BTreeMap::<_, Vec<_>>::new();
            for row in self.0.agent_list(leader.into()).await? {
                let parent = row["parent_id"].as_str().ok_or_else(damaged)?;
                agents.entry(parent.to_owned()).or_default().push(row);
            }
            let mut history = History {
                store: &self.0,
                version: &version,
                budget: Budget::default(),
                agents,
                seen: BTreeSet::new(),
            };
            let mut row = history.document(facts, agent, 0).await?;
            let mut secrets = self.1.clone();
            secrets.push(token);
            Redact::forms(secrets).json(&mut row);
            Ok(Some(row))
        })
    }

    fn export(
        &self,
        id: String,
        limit: usize,
        version: String,
        token: String,
    ) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            // Also bound expansion beyond the limit of one worker reply.
            let limit = limit.min(LIMIT);
            let Some(mut tree) = read(&self.0, &id, limit).await? else {
                return Ok(None);
            };
            let mut secrets = self.1.clone();
            secrets.push(token);
            Redact::forms(secrets).tree(&mut tree, limit)?;
            snapshot::encode(&tree, &version, BrowserClock.wall_ms(), limit).map(Some)
        })
    }

    fn import(
        &self,
        bytes: Vec<u8>,
        limit: usize,
        options: SnapshotImport,
    ) -> ApiFuture<'_, (SessionFacts, bool)> {
        Box::pin(restore::restore(&self.0, bytes, limit.min(LIMIT), options))
    }
}
