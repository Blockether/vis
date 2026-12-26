use super::*;
use serde::Deserialize;
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::foreign;
use vis_gateway_core::snapshot::trajectory::{
    Budget, CacheWarm, Document, ExtraMetrics, File, Metrics, ModelCall, Parent, StoredTurn,
    Trajectory,
};

fn map_err(_: db::Error) -> ApiError {
    unreadable()
}

// A saved trajectory has no attachment bytes.
pub(super) fn run(
    store: &dyn db::Store,
    home: &Path,
    id: &str,
    limit: usize,
    version: &str,
    token: String,
) -> Result<Option<Value>, ApiError> {
    let Some(top) = session(store, id).map_err(map_err)? else {
        return Ok(None);
    };
    let info = store.agent_info(id).map_err(map_err)?;
    let leader = info.as_ref().map_or(id, |a| a.leader_id.as_str());
    let mut relations = BTreeMap::<String, Vec<db::AgentRow>>::new();
    for agent in store.agent_list(Some(leader)).map_err(map_err)? {
        relations
            .entry(agent.parent_id.clone())
            .or_default()
            .push(agent);
    }
    // The host reads no file from the folder of a member.
    let root = top.root.as_deref().filter(|_| !top.is_member());
    let mut scrub = redact::new(home, root.map(Path::new), token);
    let mut done = BTreeSet::new();
    let mut build = Builder {
        store,
        home,
        version,
        relations,
        done: &mut done,
        scrub: &mut scrub,
        budget: Budget::new(limit),
    };
    let mut value = json!(build.document(&top, info.as_ref(), 0)?);
    scrub.json(&mut value);
    Ok(Some(value))
}

/// The part of a request health that a trajectory shows.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Health {
    #[serde(rename = "cache-warms", deserialize_with = "foreign::values")]
    cache_warms: Vec<Value>,
}

fn warms(health: &Value) -> Vec<CacheWarm> {
    let warms = foreign::view::<Health>(health).cache_warms.into_iter();
    warms
        .filter_map(|warm| CacheWarm::deserialize(warm).ok())
        .collect()
}

fn model_call(call: db::Iteration, files: Vec<File>) -> ModelCall {
    ModelCall {
        position: call.position,
        created_at: call.created_at,
        finished_at: call.finished_at,
        provider: call.llm_actual_provider,
        model: call.llm_actual_model,
        thinking: call.thinking,
        prose: call.assistant_prose,
        metrics: Metrics {
            prompt_tokens: call.input_tokens,
            completion_tokens: call.output_tokens,
            cached_tokens: call.input_cache_read_tokens,
            cost_usd: call.cost_usd,
            extra: ExtraMetrics {
                cache_creation_tokens: call.input_cache_write_tokens,
                reasoning_tokens: call.output_reasoning_tokens,
            },
        },
        warms: call.request_health.as_ref().map(warms).unwrap_or_default(),
        files,
        calls: call.forms,
    }
}

struct Builder<'a> {
    store: &'a dyn db::Store,
    home: &'a Path,
    version: &'a str,
    relations: BTreeMap<String, Vec<db::AgentRow>>,
    done: &'a mut BTreeSet<String>,
    scrub: &'a mut redact::Redact,
    budget: Budget,
}

impl Builder<'_> {
    fn document(
        &mut self,
        facts: &SessionFacts,
        info: Option<&db::AgentRow>,
        depth: usize,
    ) -> Result<Document, ApiError> {
        let s = &facts.session;
        let sid = &s.id;
        if depth > 12 || self.done.len() >= 128 {
            return Err(too_large("The session tree is too large."));
        }
        self.done.insert(sid.clone());
        if depth != 0
            && !facts.is_member()
            && let Some(root) = facts.root.as_deref().map(Path::new)
        {
            self.scrub
                .include(redact::new(self.home, Some(root), String::new()));
        }
        let mut trajectory = Trajectory::new(s);
        let mut attachments = BTreeMap::<String, Vec<File>>::new();
        for row in self.store.session_attachments_meta(sid).map_err(map_err)? {
            let info = row.attachment.info;
            if info.audience != "model" {
                attachments
                    .entry(row.iteration_id.unwrap_or(row.turn_soul_id))
                    .or_default()
                    .push(File {
                        filename: info.filename,
                        media_type: info.media_type,
                        size_bytes: info.size,
                    });
            }
        }
        for row in self.store.session_turns(sid).map_err(map_err)? {
            let calls = self
                .store
                .turn_iterations(&row.meta.id, db::IterationReadOptions::default())
                .map_err(map_err)?;
            let mut files = |id: &str| attachments.remove(id).unwrap_or_default();
            let calls = calls.into_iter().map(|call| {
                let files = files(&call.id);
                model_call(call, files)
            });
            let turn = StoredTurn {
                calls: calls.collect(),
                position: row.meta.position,
                created_at: row.meta.created_at,
                request: super::super::turn_request(&row),
                files: files(&row.meta.id),
                answer: row.content,
                input_tokens: row.input_tokens,
                output_tokens: row.output_tokens,
                cached_tokens: row.input_cache_read_tokens,
            };
            trajectory.turn(&mut self.budget, turn)?;
        }
        let cwd = if let Some(pid) = &s.project_id {
            self.store
                .project_get(pid)
                .map_err(map_err)?
                .and_then(|p| p.root)
        } else {
            None
        };
        let parent = info.map(|info| Parent {
            id: &info.parent_id,
            task: &info.task,
            depth,
        });
        let mut result =
            trajectory.finish(&mut self.budget, self.version, cwd.as_deref(), parent)?;
        let mut children = Vec::new();
        for child in self.relations.remove(sid).unwrap_or_default() {
            let id = &child.session_id;
            if !self.done.contains(id)
                && let Some(facts) = session(self.store, id).map_err(map_err)?
            {
                let row = self.document(&facts, Some(&child), depth + 1)?;
                children.push(row);
            }
        }
        result.add_children(children);
        Ok(result)
    }
}
