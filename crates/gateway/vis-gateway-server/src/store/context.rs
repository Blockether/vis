//! Select public context fields and add facts from the current session.

use super::*;

use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use vis_codec::lock::Lock;
use vis_gateway_core::store::context::{Parent, Snapshot, snapshot};

pub(super) mod cache;
use cache::Cache;

pub(super) type Contexts = Cache<(u64, u64)>;
pub(super) type Images = Cache<()>;

#[derive(PartialEq)]
pub(super) struct Identity {
    state: Option<db::SessionStateId>,
    root: Option<String>,
}

impl From<&db::SessionPageFacts> for Identity {
    fn from(page: &db::SessionPageFacts) -> Self {
        Self {
            state: page.state_id.clone(),
            root: page.root_id.clone(),
        }
    }
}

/// The identity of each session that has a cache. Only the store thread changes it.
#[derive(Clone, Default)]
pub(super) struct Identities(Arc<Lock<BTreeMap<String, Identity>>>);

impl Identities {
    /// True when `page` shows the identity that the store thread saw last.
    pub(super) fn has(&self, sid: &str, page: &db::SessionPageFacts) -> bool {
        self.0
            .lock()
            .get(sid)
            .is_some_and(|known| known.state == page.state_id && known.root == page.root_id)
    }
}

#[derive(Clone, Default)]
pub(super) struct Public(Arc<Mutex<Cache<()>>>);

impl Public {
    fn lock(&self) -> MutexGuard<'_, Cache<()>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn remove(&self, sid: &str) {
        self.lock().remove(sid);
    }
}

type Shells = serde_json::Map<String, Value>;

#[cfg(test)]
mod shell_tests;

#[derive(Clone, Default)]
pub(super) struct ShellSamples(Arc<Mutex<Cache<()>>>);

impl ShellSamples {
    fn lock(&self) -> MutexGuard<'_, Cache<()>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn remove(&self, sid: &str) {
        self.lock().remove(sid);
    }

    pub(super) fn current(&self, sid: &str) -> Shells {
        match self.lock().get(sid, (), Instant::now()) {
            Some(Value::Object(shells)) => shells,
            _ => Shells::new(),
        }
    }
}

impl NativeStore {
    pub(crate) fn set_session_shells(&self, sid: &str, shells: &Shells) {
        if shells.is_empty() {
            self.shells.remove(sid);
            return;
        }
        let mut cache = self.shells.lock();
        let now = Instant::now();
        if cache.touch(sid, (), now).and_then(Value::as_object) != Some(shells) {
            cache.replace(sid, (), Value::Object(shells.clone()), now);
        }
    }

    pub(crate) fn set_session_public(&self, sid: &str, mut fields: serde_json::Map<String, Value>) {
        // Worker permissions and pending council replies belong to the active call.
        let mut public = serde_json::Map::new();
        if let Some(env @ Value::Object(_)) = fields.shift_remove("session_env") {
            public.insert("session_env".into(), env);
        }
        if let Some(access) = fields.get("session_access")
            && let Some(jailed) = access.get("is_jailed").and_then(Value::as_bool)
        {
            let mut shown = serde_json::Map::new();
            shown.insert("is_jailed".into(), Value::Bool(jailed));
            if access.get("changes_require").and_then(Value::as_str) == Some("reload") {
                shown.insert("changes_require".into(), json!("reload"));
            }
            public.insert("session_access".into(), Value::Object(shown));
        }
        if let Some(spaces) = fields
            .get("session_council")
            .and_then(|v| v.get("space_ids"))
            .filter(|v| v.is_array())
        {
            public.insert("session_council".into(), json!({"space_ids":spaces}));
        }
        if public.is_empty() {
            self.public.remove(sid);
        } else {
            self.public
                .lock()
                .put(sid, (), Value::Object(public), Instant::now());
        }
    }

    pub(crate) fn session_utilization(&self, sid: String) -> StoreFuture<'_, Option<Value>> {
        self.read(move |r| utilization(r.db, &sid))
    }

    /// The estimate belongs only to the rebuilt request at this session revision.
    pub(crate) fn project_input(
        &self,
        run: vis_engine::driver::Run,
        tokens: u64,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            let sid = &run.session_id;
            let Some(revision) = w.db.context_revision(sid)? else {
                return Ok(());
            };
            if !w
                .db
                .turn_run_is_session_tip(sid, &run.turn_id, &run_state(&run))?
            {
                return Ok(());
            }
            if let Some(mut view) = w.core_context(sid)?
                && let Some(usage) = stale_utilization_mut(&mut view)
                && w.db.context_revision(sid)? == Some(revision)
            {
                usage.insert("projected_input_tokens".into(), Value::from(tokens));
                w.contexts.put(sid, revision, view, Instant::now());
            }
            Ok(())
        })
    }

    pub(crate) fn save_pressure(
        &self,
        run: vis_engine::driver::Run,
        measurement: Value,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let saved =
                w.db.save_pressure(&run.turn_id, &run_state(&run), &measurement)?;
            if saved {
                w.prime_identity(&run.session_id);
            }
            Ok(saved)
        })
    }
}

fn stale_utilization_mut(view: &mut Value) -> Option<&mut serde_json::Map<String, Value>> {
    let usage = view.get_mut("session_utilization")?.as_object_mut()?;
    usage.get("stale")?.as_bool()?.then_some(usage)
}

fn utilization(db: &dyn db::Store, sid: &str) -> db::Result<Option<Value>> {
    let pressure = db.session_pressure(sid)?;
    let mut view = if let Some(measurement) = pressure.measurement.filter(Value::is_object) {
        Some(measurement)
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
    if pressure.stale {
        let view = view.get_or_insert_with(|| json!({}));
        if let Some(fields) = view.as_object_mut() {
            fields.insert("stale".into(), true.into());
        }
    }
    Ok(view)
}

fn context_fields(view: Value) -> serde_json::Map<String, Value> {
    if let Value::Object(fields) = view {
        fields
    } else {
        serde_json::Map::new()
    }
}

fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<(Identity, Value)>> {
    let Some(page) = db.session_page_facts(&[sid.into()])?.remove(sid) else {
        return Ok(None);
    };
    super::check_page(&page)?;
    let measured = utilization(db, sid)?;
    let last = db.session_context_tail(sid)?;
    let scope = last
        .as_ref()
        .map_or((1, 1), |tip| (tip.position.max(1), tip.iteration));
    let mut view = context_fields(snapshot(Snapshot {
        sid,
        channel: &page.session.channel,
        root: page.root.as_deref(),
        vcs_kind: None,
        parent: page.agent.as_ref().map(|child| Parent {
            leader: &child.leader_id,
            id: &child.parent_id,
            team: &child.team_id,
        }),
        scope,
        goal: page.session.goal.as_ref(),
    }));
    if let Some(measured) = measured {
        view.insert("session_utilization".into(), measured);
    }
    Ok(Some((Identity::from(&page), Value::Object(view))))
}

impl Worker {
    /// A projection exists only while this revision is live. Never rebuild it from history.
    pub(super) fn projected_input(&mut self, sid: &str) -> db::Result<Option<u64>> {
        let Some(revision) = self.db.context_revision(sid)? else {
            return Ok(None);
        };
        Ok(self
            .contexts
            .touch(sid, revision, Instant::now())
            .and_then(|view| {
                view.pointer("/session_utilization/projected_input_tokens")?
                    .as_u64()
            }))
    }

    pub(super) fn forget_context(&mut self, sid: &str) {
        self.identities.0.lock().remove(sid);
        self.contexts.remove(sid);
        self.public.remove(sid);
        self.omitted.remove(sid);
        self.shells.remove(sid);
    }

    // Samples can outlive the core entry. Keep their identity until all four
    // bounded caches have dropped the session.
    fn prune_identities(&mut self) {
        let public = self.public.lock();
        let shells = self.shells.lock();
        self.identities.0.lock().retain(|sid, _| {
            self.contexts.contains(sid)
                || self.omitted.contains(sid)
                || public.contains(sid)
                || shells.contains(sid)
        });
    }

    pub(super) fn session_page(&mut self, sid: &str) -> db::Result<Option<db::SessionPageFacts>> {
        let page = self.db.session_page_facts(&[sid.into()])?.remove(sid);
        if let Some(current) = &page {
            self.observe_identity(sid, Identity::from(current));
        } else {
            self.forget_context(sid);
        }
        Ok(page)
    }

    // Replay and pressure can precede the first context or scope read.
    fn prime_identity(&mut self, sid: &str) {
        let known = self.identities.0.lock().contains_key(sid);
        if !known && self.session_page(sid).is_err() {
            self.forget_context(sid);
        }
    }

    fn observe_identity(&mut self, sid: &str, identity: Identity) {
        if self.identities.0.lock().get(sid) == Some(&identity) {
            return;
        }
        // A sample published before any identity was known cannot be trusted.
        self.forget_context(sid);
        // Four caches plus one batch between sweeps.
        let sessions = self.identities.0.lock().len();
        if sessions >= 5 * db::CONTEXT_CACHE_SESSIONS {
            self.prune_identities();
        }
        self.identities.0.lock().insert(sid.to_owned(), identity);
    }

    fn core_context(&mut self, sid: &str) -> db::Result<Option<Value>> {
        const ATTEMPTS: usize = 3;
        let mut before = self.db.context_revision(sid)?;
        if let Some(revision) = before
            && let Some(view) = self.contexts.get(sid, revision, Instant::now())
        {
            return Ok(Some(view));
        }
        self.contexts.remove(sid);
        for _ in 0..ATTEMPTS {
            #[cfg(test)]
            {
                self.contexts.builds += 1;
            }
            let view = read(&*self.db, sid)?;
            #[cfg(test)]
            revision_tests::after_read(&*self.db, sid, view.is_some())?;

            // A commit can invalidate any fact, including a missing session.
            let after = self.db.context_revision(sid)?;
            if before != after {
                before = after;
                continue;
            }
            let Some((identity, view)) = view else {
                self.forget_context(sid);
                return Ok(None);
            };
            self.observe_identity(sid, identity);
            if let Some(revision) = after {
                self.contexts
                    .put(sid, revision, view.clone(), Instant::now());
            }
            return Ok(Some(view));
        }
        Err(db::Error::Invalid(
            "The store changed repeatedly while reading session context. Retry the request.",
        ))
    }

    pub(super) fn set_omitted_images(&mut self, sid: &str, value: Value) {
        if value.is_null() {
            self.omitted.remove(sid);
        } else {
            self.prime_identity(sid);
            self.omitted.put(sid, (), value, Instant::now());
        }
    }

    pub(super) fn expire_contexts(&mut self) {
        let now = Instant::now();
        self.contexts.expire(now);
        self.omitted.expire(now);
        self.public.lock().expire(now);
        self.shells.lock().expire(now);
    }

    pub(super) fn session_context(&mut self, sid: &str) -> db::Result<Option<Value>> {
        let Some(view) = self.core_context(sid)? else {
            return Ok(None);
        };
        let mut view = context_fields(view);
        view.insert(
            "session_apps".into(),
            Value::Array(self.views.app_notes(sid)?.1),
        );
        if let Some(images) = self.omitted.get(sid, (), Instant::now()) {
            view.insert("session_omitted_images".into(), images);
        }
        // Collect samples before the worker can switch to another session state.
        let public = self.public.lock().get(sid, (), Instant::now());
        if let Some(Value::Object(fields)) = public {
            view.extend(fields);
        }
        view.insert(
            "session_shells".into(),
            Value::Object(self.shells.current(sid)),
        );
        Ok(Some(Value::Object(view)))
    }
}

impl NativeStore {
    /// The host does not look into the folder of a member.
    pub(super) fn overlay_context(sid: &str, view: Value, is_member: bool) -> Value {
        let mut view = context_fields(view);
        debug_assert_eq!(view.get("session_id").and_then(Value::as_str), Some(sid));
        if let Some(root) = view.get("session_root").and_then(Value::as_str) {
            let (kind, shown) = if is_member {
                ("none", root.to_owned())
            } else {
                let home = std::env::var_os("HOME").map(PathBuf::from);
                let shown = home_relative(Path::new(root), home.as_deref());
                (crate::host::vc::vcs_kind(root), shown)
            };
            view.insert("session_root".into(), Value::String(shown));
            view.insert("session_vc".into(), json!({"kind":kind}));
        }
        Value::Object(view)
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
mod revision_tests {
    use super::*;

    thread_local! {
        static WRITES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    // Commit on this worker between the fact reads and the revision check.
    pub(super) fn after_read(db: &dyn db::Store, sid: &str, present: bool) -> db::Result<()> {
        let remaining = WRITES.get();
        if remaining > 0 {
            WRITES.set(remaining - 1);
            if present {
                db.session_change_root(sid, &format!("/work/{remaining}"))?;
            } else {
                db.session_create(&db::NewSession {
                    id: (remaining == 1).then(|| sid.to_owned()),
                    root: "/other".into(),
                    ..Default::default()
                })?;
            }
        }
        Ok(())
    }

    #[tokio::test]
    async fn only_stable_reads_return_and_populate_the_cache() {
        let home = crate::store::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        store
            .call(|w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                WRITES.set(1);
                for _ in 0..2 {
                    assert_eq!(
                        w.core_context(&sid)?.unwrap().get("session_root"),
                        Some(&json!("/work/1"))
                    );
                }
                assert_eq!(w.contexts.builds, 2);

                w.db.session_change_root(&sid, "/changed")?;
                WRITES.set(10);
                let err = w.core_context(&sid).unwrap_err();
                assert!(err.to_string().contains("changed"));
                assert_eq!(w.contexts.builds, 5);
                WRITES.set(0);
                assert_eq!(
                    w.core_context(&sid)?.unwrap().get("session_root"),
                    Some(&json!("/work/8"))
                );
                assert_eq!(w.contexts.builds, 6);
                Ok(())
            })
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn unstable_absence_preserves_overlays_until_confirmed() {
        let home = crate::store::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        store
            .call(|w| {
                let sid = "missing";
                w.set_omitted_images(sid, json!({"items":[]}));
                WRITES.set(10);
                let err = w.core_context(sid).unwrap_err();
                assert!(err.to_string().contains("changed"));
                assert_eq!(w.contexts.builds, 3);
                assert!(w.omitted.get(sid, (), Instant::now()).is_some());
                WRITES.set(0);
                assert!(w.core_context(sid)?.is_none());
                assert!(w.omitted.get(sid, (), Instant::now()).is_none());

                WRITES.set(1);
                assert_eq!(
                    w.core_context(sid)?.unwrap().get("session_root"),
                    Some(&json!("/other"))
                );
                Ok(())
            })
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn host_overlay_preserves_worker_samples_for_non_string_roots() {
        let view = json!({
            "session_id":"sid",
            "session_root":42,
            "session_access":{"is_jailed":false},
            "session_shells":{"live":{}}
        });
        assert_eq!(
            NativeStore::overlay_context("sid", view.clone(), false),
            view
        );
    }

    #[tokio::test]
    async fn malformed_public_fields_keep_valid_access_and_shells() {
        let home = crate::store::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let fields = json!({
            "session_access":{"is_jailed":false,"changes_require":"reload","private":true},
            "session_council":false
        });
        let sid = store
            .call(|w| {
                w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
            })
            .await
            .unwrap();
        assert!(store.session_scope(sid.clone()).await.unwrap().is_some());
        store.set_session_public(&sid, fields.as_object().unwrap().clone());
        let expected = json!({
            "session_access":{"is_jailed":false,"changes_require":"reload"},
            "session_shells":{}
        });
        let view = store.session_context(sid).await.unwrap().unwrap();
        assert_eq!(view.get("session_shells"), expected.get("session_shells"));
        assert_eq!(view.get("session_access"), expected.get("session_access"));
        assert!(view.get("session_council").is_none());
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn projected_input_only_lives_in_the_active_runs_cached_view() {
        let home = crate::store::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = store
            .call(|w| {
                let session_id = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                let turn_id = w.db.turn_create(&db::NewTurn {
                    session_id: session_id.clone(),
                    ..Default::default()
                })?;
                let run_id = w.db.turn_states(&turn_id)?[0].state_id.clone();
                assert!(w.db.save_folds(&turn_id, &run_id, 0, &json!([]))?);
                Ok(vis_engine::driver::Run {
                    session_id,
                    turn_id,
                    run_id: run_id.into_string(),
                })
            })
            .await
            .unwrap();
        let sid = run.session_id.clone();
        store.project_input(run.clone(), 42).await.unwrap();
        let mut stale = run.clone();
        stale.run_id = "expired".into();
        store.project_input(stale, 99).await.unwrap();
        let view = || store.session_context(sid.clone());
        assert_eq!(
            view().await.unwrap().unwrap()["session_utilization"],
            json!({"stale":true,"projected_input_tokens":42})
        );
        store
            .call(|w| {
                w.contexts = Default::default();
                Ok(())
            })
            .await
            .unwrap();
        assert_eq!(
            view().await.unwrap().unwrap()["session_utilization"],
            json!({"stale":true})
        );
        let fresh = json!({"latest_measured_input_tokens":45});
        assert!(
            store
                .save_pressure(run.clone(), fresh.clone())
                .await
                .unwrap()
        );
        store.project_input(run, 99).await.unwrap();
        assert_eq!(view().await.unwrap().unwrap()["session_utilization"], fresh);
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn warm_context_overlays_live_facts_and_rebuilds_after_eviction() {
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
                let state = w.db.turn_states(&turn)?[0].state_id.clone();
                let measurement = json!({"latest_measured_input_tokens":42000});
                assert!(w.db.save_pressure(&turn, &state, &measurement)?);
                assert!(w.db.save_folds(&turn, &state, 0, &json!([]))?);
                Ok(sid)
            })
            .await
            .unwrap();
        let view = || store.session_context(sid.clone());
        let public = view().await.unwrap().unwrap();
        assert_eq!(public.get("session_shells"), Some(&json!({})));
        assert_eq!(
            public
                .get("session_utilization")
                .and_then(|v| v.get("latest_measured_input_tokens")),
            Some(&json!(42000))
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
            view().await.unwrap().unwrap().get("session_shells"),
            Some(&json!({"live":{}}))
        );
        let fields = json!({
            "session_env":{"host":{"os":"linux"}},
            "session_access":{"is_jailed":true,"filesystem":"private"},
            "session_council":{"space_ids":["team"],"pending_replies":["private"]},
            "session_id":"forged", "private":true
        });
        store.set_session_public(&sid, fields.as_object().unwrap().clone());
        let id = sid.clone();
        store
            .call(move |w| {
                w.set_omitted_images(&id, json!({"items":[]}));
                w.views.note(&id, "page", None, Some("fresh".into()))?;
                Ok(())
            })
            .await
            .unwrap();
        let warm = view().await.unwrap().unwrap();
        assert_eq!(
            warm.get("session_id").and_then(Value::as_str),
            Some(sid.as_str())
        );
        assert_eq!(warm.get("session_env"), fields.get("session_env"));
        assert_eq!(warm.get("session_access"), Some(&json!({"is_jailed":true})));
        assert_eq!(
            warm.get("session_council"),
            Some(&json!({"space_ids":["team"]}))
        );
        assert!(warm.get("private").is_none());
        assert_eq!(
            warm.get("session_apps")
                .and_then(|v| v.get(0))
                .and_then(|v| v.get("agent_note")),
            Some(&json!("fresh"))
        );
        assert_eq!(
            warm.get("session_omitted_images")
                .and_then(|v| v.get("items")),
            Some(&json!([]))
        );
        store
            .call(|w| {
                assert_eq!(w.contexts.builds, 1);
                w.contexts = Default::default();
                Ok(())
            })
            .await
            .unwrap();
        assert_eq!(view().await.unwrap().unwrap(), warm);
        store.set_session_public(&sid, Default::default());
        let id = sid.clone();
        store
            .call(move |w| w.db.session_change_root(&id, "/changed"))
            .await
            .unwrap();
        let changed = view().await.unwrap().unwrap();
        assert_eq!(changed.get("session_root"), Some(&json!("/changed")));
        assert!(changed.get("session_council").is_none());
        assert!(changed.get("session_access").is_none());
        store.set_session_shells(&sid, &Default::default());
        assert_eq!(
            view().await.unwrap().unwrap().get("session_shells"),
            Some(&json!({}))
        );
        store.set_session_shells(&sid, &live);
        store.set_session_public(&sid, fields.as_object().unwrap().clone());
        store.session_delete(sid.clone()).await.unwrap();
        assert!(store.shells.current(&sid).is_empty());
        assert!(store.public.lock().get(&sid, (), Instant::now()).is_none());
        assert!(view().await.unwrap().is_none());
        drop(store);
        worker.join().unwrap();
    }

    #[test]
    fn iteration_measurement_reaches_session_context_until_replaced() {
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
        assert!(utilization(&db, &sid).unwrap().is_none());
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
        let view = || read(&db, &sid).unwrap().unwrap().1;
        assert_eq!(view().get("session_utilization"), Some(&prior));
        assert_eq!(utilization(&db, &sid).unwrap(), Some(prior));
        let current = json!({"model_input_limit":1000000,"auto_compress_above":900000,"latest_measured_input_tokens":23104});
        let state = db.turn_states(&next).unwrap()[0].state_id.clone();
        assert!(db.save_pressure(&next, &state, &current).unwrap());
        db.turn_finish(
            &next,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(view().get("session_utilization"), Some(&current));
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
