//! Select public context fields and add facts from the current session.

use super::*;

use vis_core::store::context::{Parent, Snapshot, snapshot};

impl NativeStore {
    pub(crate) fn session_utilization(&self, sid: String) -> StoreFuture<'_, Option<Value>> {
        self.call(move |w| {
            let saved = w.db.session_latest_ctx(&sid)?;
            utilization(&*w.db, &sid, saved.as_ref())
        })
    }

    pub(crate) fn merge_turn_context(
        &self,
        run: vis_engine::driver::Run,
        fields: serde_json::Map<String, Value>,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.turn_merge_ctx(&run.turn_id, &run.run_id, fields))
    }
}

/// A pre-upgrade turn stored the measurement only on its iteration.
fn utilization(db: &dyn db::Store, sid: &str, saved: Option<&Value>) -> db::Result<Option<Value>> {
    if let Some(view) = saved
        .and_then(|ctx| ctx.get("session_utilization"))
        .filter(|v| v.is_object())
    {
        return Ok(Some(view.clone()));
    }
    Ok(db
        .session_last_measurement(sid)?
        .and_then(|(tokens, health)| {
            Some(json!({
                "latest_measured_input_tokens": tokens,
                "model_input_limit": health.get("model_input_limit")?.as_u64()?,
                "auto_compress_above": health.get("budget_tokens")?.as_u64()?,
            }))
        }))
}

pub(super) struct Facts {
    page: db::SessionPageFacts,
    served: Option<(String, String)>,
    scope: (i64, i64),
    saved: Option<Value>,
    measured: Option<Value>,
}

pub(super) fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<Facts>> {
    let Some(page) = db.session_page_facts(&[sid.into()])?.remove(sid) else {
        return Ok(None);
    };
    let saved = db.session_latest_ctx(sid)?;
    let measured = utilization(db, sid, saved.as_ref())?;
    let last = db.session_context_tail(sid)?;
    let (turn, iter) = last
        .as_ref()
        .map_or((1, 1), |tip| (tip.position.max(1), tip.iteration));
    Ok(Some(Facts {
        page,
        served: last.and_then(|tip| tip.provider.zip(tip.model)),
        scope: (turn, iter),
        saved,
        measured,
    }))
}

impl Facts {
    pub(super) fn project(self, sid: &str) -> Value {
        let Self {
            page,
            served,
            scope,
            saved,
            measured,
        } = self;
        let vcs_kind = page.root.as_deref().map(crate::host::vc::vcs_kind);
        let home = std::env::var_os("HOME").map(PathBuf::from);
        let shown = page
            .root
            .as_ref()
            .map(|root| home_relative(Path::new(root), home.as_deref()));
        let mut view = snapshot(Snapshot {
            sid,
            channel: &page.session.channel,
            root: shown.as_deref(),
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
        });
        if let (Some(measured), Some(fields)) = (measured, view.as_object_mut()) {
            fields.insert("session_utilization".into(), measured);
        }
        view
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
    fn pre_upgrade_measurement_reaches_session_context_until_replaced() {
        use db::{IterationStore, SessionStore, TurnStore};
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let create = || {
            db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap()
        };
        let turn = create();
        assert!(utilization(&db, &sid, None).unwrap().is_none());
        for tokens in [84000, 380291] {
            db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                tokens: Some(db::Tokens {
                    input: Some(tokens),
                    ..Default::default()
                }),
                request_health: Some(json!({"model_input_limit":1000000,"budget_tokens":900000})),
                ..Default::default()
            })
            .unwrap();
        }
        db.turn_finish(
            &turn,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let next = create();
        let prior = json!({"model_input_limit":1000000,"auto_compress_above":900000,"latest_measured_input_tokens":380291});
        let view = || read(&db, &sid).unwrap().unwrap().project(&sid);
        assert_eq!(view()["session_utilization"], prior);
        assert_eq!(utilization(&db, &sid, None).unwrap(), Some(prior));
        let current = json!({"model_input_limit":1000000,"auto_compress_above":900000,"latest_measured_input_tokens":23104});
        let state = db.turn_states(&next).unwrap()[0].state_id.clone();
        let fields = serde_json::Map::from_iter([("session_utilization".into(), current.clone())]);
        assert!(db.turn_merge_ctx(&next, &state, fields).unwrap());
        db.turn_finish(
            &next,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(view()["session_utilization"], current);
    }

    #[test]
    fn root_under_home_reads_as_tilde() {
        let home = Path::new("/home/user");
        for (path, home, expected) in [
            ("/home/user/project", Some(home), "~/project"),
            ("/home/user", Some(home), "~/"),
            ("/srv/work", Some(home), "/srv/work"),
            ("/home/username", Some(home), "/home/username"),
            ("/srv/work", None, "/srv/work"),
        ] {
            assert_eq!(
                home_relative(Path::new(path), home),
                expected,
                "{path} {home:?}"
            );
        }
    }
}
