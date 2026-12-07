use super::*;
use std::collections::{BTreeMap, BTreeSet};
use vis_core::snapshot::trajectory::{Budget, Parent, Trajectory, add_children};

fn map_err(_: db::Error) -> ApiError {
    unreadable()
}

// A saved trajectory has no attachment bytes.
pub(super) fn run(
    store: &db::SqliteStore,
    home: &Path,
    id: &str,
    version: &str,
    token: String,
) -> Result<Option<Value>, ApiError> {
    let Some(top) = session(store, id).map_err(map_err)? else {
        return Ok(None);
    };
    let info = store.agent_info(id).map_err(map_err)?;
    let leader = info.as_ref().map_or(id, |a| a.leader_id.as_str());
    let mut relations = BTreeMap::<String, Vec<db::Agent>>::new();
    for agent in store.agent_list(Some(leader)).map_err(map_err)? {
        relations
            .entry(agent.parent_id.clone())
            .or_default()
            .push(agent);
    }
    let mut scrub = redact::new(
        home,
        top.workspace.as_ref().map(|w| Path::new(&w.root)),
        token,
    );
    let mut done = BTreeSet::new();
    let mut build = Builder {
        store,
        home,
        version,
        relations,
        done: &mut done,
        scrub: &mut scrub,
        budget: Budget::default(),
    };
    let mut value = build.document(&top, info.as_ref(), 0)?;
    scrub.json(&mut value);
    Ok(Some(value))
}

struct Builder<'a> {
    store: &'a db::SqliteStore,
    home: &'a Path,
    version: &'a str,
    relations: BTreeMap<String, Vec<db::Agent>>,
    done: &'a mut BTreeSet<String>,
    scrub: &'a mut redact::Redact,
    budget: Budget,
}

impl Builder<'_> {
    fn document(
        &mut self,
        facts: &SessionFacts,
        info: Option<&db::Agent>,
        depth: usize,
    ) -> Result<Value, ApiError> {
        let s = &facts.session;
        let sid = &s.id;
        if depth > 12 || self.done.len() >= 128 {
            return Err(too_large("The session tree is too large."));
        }
        self.done.insert(sid.clone());
        if depth != 0
            && let Some(root) = facts.workspace.as_ref().map(|w| Path::new(&w.root))
        {
            self.scrub
                .include(redact::new(self.home, Some(root), String::new()));
        }
        let mut trajectory = Trajectory::new(s);
        let mut attachments = BTreeMap::<String, Vec<Value>>::new();
        for row in self.store.session_attachments_meta(sid).map_err(map_err)? {
            let info = row.attachment.info;
            if info.audience != "model" {
                attachments.entry(row.iteration_id.unwrap_or(row.turn_soul_id)).or_default()
                    .push(json!({"filename":info.filename,"media_type":info.media_type,"size_bytes":info.size}));
            }
        }
        for row in self.store.session_turns(sid).map_err(map_err)? {
            let steps = self
                .store
                .turn_iterations(&row.meta.id, db::IterationReadOptions::default())
                .map_err(map_err)?
                .into_iter()
                .map(|it| {
                    let files = attachments.remove(&it.id);
                    let mut step = json!(it);
                    if let Some(files) = files {
                        step["attachments"] = json!(files);
                    }
                    step
                })
                .collect::<Vec<_>>();
            let request = super::super::turn_request(&row);
            let files = attachments.remove(&row.meta.id);
            let mut row = json!(row);
            row["request"] = json!(request);
            row["attachments"] = json!(files);
            trajectory.turn(&mut self.budget, &row, &steps)?;
        }
        let cwd = if let Some(pid) = &s.project_id {
            self.store
                .project_get(pid)
                .map_err(map_err)?
                .and_then(|p| p.workspace_root)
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
        add_children(&mut result, children);
        Ok(result)
    }
}
