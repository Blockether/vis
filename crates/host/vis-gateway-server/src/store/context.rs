//! Select public context fields and add facts from the current session.

use super::*;

use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use vis_gateway_core::store::context::{Parent, Snapshot, snapshot};

type Shells = serde_json::Map<String, Value>;

#[derive(Clone, Default)]
pub(super) struct ShellSamples(Arc<Mutex<BTreeMap<String, Shells>>>);

impl ShellSamples {
    fn sessions(&self) -> MutexGuard<'_, BTreeMap<String, Shells>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn remove(&self, sid: &str) {
        self.sessions().remove(sid);
    }

    pub(super) fn current(&self, sid: &str) -> Shells {
        self.sessions().get(sid).cloned().unwrap_or_default()
    }
}

impl NativeStore {
    pub(crate) fn set_session_shells(&self, sid: &str, shells: &Shells) {
        if shells.is_empty() {
            self.shells.remove(sid);
            return;
        }
        let mut samples = self.shells.sessions();
        if samples.get(sid) != Some(shells) {
            samples.insert(sid.into(), shells.clone());
        }
    }

    pub(crate) fn session_utilization(&self, sid: String) -> StoreFuture<'_, Option<Value>> {
        self.call(move |w| {
            let mut saved = w.db.session_latest_ctx(&sid)?;
            utilization(&*w.db, &sid, saved.as_mut())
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
fn utilization(
    db: &dyn db::Store,
    sid: &str,
    saved: Option<&mut Value>,
) -> db::Result<Option<Value>> {
    let pending = saved.as_deref().filter(|ctx| ctx["pressure_stale"] == true);
    let stale = pending.is_some();
    let projected = pending.and_then(|ctx| ctx["projected_input_tokens"].as_u64());
    let mut view = if let Some(view) = saved
        .and_then(Value::as_object_mut)
        .and_then(|fields| fields.shift_remove("session_utilization"))
        .filter(|v| v.is_object())
    {
        Some(view)
    } else {
        db.session_last_measurement(sid)?
            .and_then(|(tokens, health)| {
                Some(json!({
                    "latest_measured_input_tokens": tokens,
                    "model_input_limit": health.get("model_input_limit")?.as_u64()?,
                    "auto_compress_above": health.get("budget_tokens")?.as_u64()?,
                }))
            })
    };
    if stale {
        let measurement = view.get_or_insert_with(|| json!({}));
        measurement["stale"] = Value::Bool(true);
        if let Some(tokens) = projected {
            measurement["projected_input_tokens"] = json!(tokens);
        }
    }
    Ok(view)
}

pub(super) struct Facts {
    page: db::SessionPageFacts,
    scope: (i64, i64),
    saved: Option<Value>,
    measured: Option<Value>,
    pub(super) apps: Vec<Value>,
}

pub(super) fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<Facts>> {
    let Some(page) = db.session_page_facts(&[sid.into()])?.remove(sid) else {
        return Ok(None);
    };
    let mut saved = db.session_latest_ctx(sid)?;
    if let Some(fields) = saved.as_mut().and_then(Value::as_object_mut) {
        fields.shift_remove("session_shells");
    }
    let measured = utilization(db, sid, saved.as_mut())?;
    let last = db.session_context_tail(sid)?;
    let (turn, iter) = last
        .as_ref()
        .map_or((1, 1), |tip| (tip.position.max(1), tip.iteration));
    Ok(Some(Facts {
        page,
        scope: (turn, iter),
        saved,
        measured,
        apps: Vec::new(),
    }))
}

impl Facts {
    pub(super) fn project(self, sid: &str) -> Value {
        let Self {
            page,
            scope,
            saved,
            measured,
            apps,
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
            scope,
            goal: page.session.goal.as_ref(),
            saved: saved.as_ref(),
        });
        view["session_apps"] = Value::Array(apps);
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

    #[tokio::test]
    async fn public_shells_follow_store_clones_and_ignore_saved_samples() {
        fn assert_send_sync<T: Send + Sync>() {}
        assert_send_sync::<NativeStore>();
        let home = crate::store::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let sid = store
            .call(|w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                let turn = w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    ..Default::default()
                })?;
                w.db.turn_finish(
                    &turn,
                    &db::FinishTurn {
                        ctx: Some(json!({
                            "session_shells":{"stale":{}},
                            "pressure_stale":true,
                            "session_utilization":{"latest_measured_input_tokens":42000}
                        })),
                        ..Default::default()
                    },
                )?;
                Ok(sid)
            })
            .await
            .unwrap();
        let view = || store.session_context(sid.clone());
        let public = view().await.unwrap().unwrap();
        assert_eq!(public["session_shells"], json!({}));
        assert_eq!(
            public["session_utilization"]["latest_measured_input_tokens"],
            42000
        );
        let restored = store
            .session_utilization(sid.clone())
            .await
            .unwrap()
            .unwrap();
        assert_eq!(restored["stale"], true);
        assert_eq!(public["session_utilization"], restored);
        let live = [("live".into(), json!({}))].into_iter().collect();
        let publisher = store.clone();
        thread::scope(|scope| {
            scope.spawn(|| {
                publisher.set_session_shells(&sid, &live);
            });
        });
        drop(publisher);
        assert_eq!(
            view().await.unwrap().unwrap()["session_shells"],
            json!({"live":{}})
        );
        store.set_session_shells(&sid, &Default::default());
        assert_eq!(view().await.unwrap().unwrap()["session_shells"], json!({}));
        store.set_session_shells(&sid, &live);
        store.session_delete(sid.clone()).await.unwrap();
        assert!(store.shells.current(&sid).is_empty());
        drop(store);
        worker.join().unwrap();
    }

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
