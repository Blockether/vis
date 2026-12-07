//! Select public context fields and add facts from the current session.

use super::*;

use vis_core::store::context::{Parent, Snapshot, Workspace, snapshot};

impl NativeStore {
    pub(crate) fn merge_turn_context(
        &self,
        run: vis_engine::driver::Run,
        fields: serde_json::Map<String, Value>,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.turn_merge_ctx(&run.turn_id, &run.run_id, fields))
    }
}

pub(super) struct Facts {
    page: db::SessionPageFacts,
    served: Option<(String, String)>,
    scope: (i64, i64),
    saved: Option<Value>,
}

pub(super) fn read(db: &db::SqliteStore, sid: &str) -> db::Result<Option<Facts>> {
    let Some(page) = db.session_page_facts(&[sid.into()])?.remove(sid) else {
        return Ok(None);
    };
    let saved = db.session_latest_ctx(sid)?;
    let last = db.session_context_tail(sid)?;
    let (turn, iter) = last
        .as_ref()
        .map_or((1, 1), |tip| (tip.position.max(1), tip.iteration));
    Ok(Some(Facts {
        page,
        served: last.and_then(|tip| tip.provider.zip(tip.model)),
        scope: (turn, iter),
        saved,
    }))
}

impl Facts {
    pub(super) async fn project(self, sid: &str) -> Value {
        let Self {
            page,
            served,
            scope,
            saved,
        } = self;
        let vcs_kind = match &page.workspace {
            Some(w) => Some(crate::host::workspace_git::vcs_kind(&w.root).await),
            None => None,
        };
        let home = std::env::var_os("HOME").map(PathBuf::from);
        let shown = page
            .workspace
            .as_ref()
            .map(|w| home_relative(Path::new(&w.root), home.as_deref()));
        snapshot(Snapshot {
            sid,
            channel: &page.session.channel,
            state_id: page.state_id.as_deref(),
            workspace: page
                .workspace
                .as_ref()
                .zip(shown.as_deref())
                .map(|(w, root)| Workspace {
                    id: &w.id,
                    root,
                    label: w.label.as_deref(),
                }),
            vcs_kind,
            parent: page.agent.as_ref().map(|child| Parent {
                leader: &child.leader_id,
                id: &child.parent_id,
                team: &child.team_id,
            }),
            routing_locked: page.is_routing_locked,
            routed: served
                .as_ref()
                .map(|(p, m)| (p.as_str(), m.as_str()))
                .or_else(|| {
                    page.session
                        .provider
                        .as_deref()
                        .zip(page.session.model.as_deref())
                }),
            scope,
            goal: page.session.goal.as_ref(),
            saved: saved.as_ref(),
        })
    }
}

/// Show a path at or under the user home as `~/...`, like the pinned
/// `paths/abbreviate-home`. Other paths stay as they are.
pub(crate) fn home_relative(path: &Path, home: Option<&Path>) -> String {
    let Some(home) = home.filter(|h| h.is_absolute()) else {
        return path.display().to_string();
    };
    let tail = path.strip_prefix(home).map(Path::to_path_buf).or_else(|_| {
        let real = fs::canonicalize(home)?;
        let path = fs::canonicalize(path)?;
        path.strip_prefix(real)
            .map(Path::to_path_buf)
            .map_err(io::Error::other)
    });
    tail.map_or_else(
        |_| path.display().to_string(),
        |tail| {
            let parts: Vec<_> = tail.iter().map(|p| p.to_string_lossy()).collect();
            format!("~/{}", parts.join("/"))
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn workspace_under_home_reads_as_tilde() {
        let home = Path::new("/home/user");
        assert_eq!(
            home_relative(Path::new("/home/user/workspace"), Some(home)),
            "~/workspace"
        );
        assert_eq!(home_relative(Path::new("/home/user"), Some(home)), "~/");
        assert_eq!(
            home_relative(Path::new("/srv/work"), Some(home)),
            "/srv/work"
        );
        assert_eq!(
            home_relative(Path::new("/home/username"), Some(home)),
            "/home/username"
        );
        assert_eq!(home_relative(Path::new("/srv/work"), None), "/srv/work");
    }
}
