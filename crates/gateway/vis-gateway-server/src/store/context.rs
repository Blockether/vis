//! Select public context fields and add facts from the current session.

use super::*;

use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use vis_codec::lock::Lock;
use vis_contract::{
    context::{OmittedImages, SessionContext, Utilization, VersionControl, VersionControlKind},
    usage::StoredHealth,
};
use vis_engine::context::PublicFacts;
use vis_gateway_core::{
    services::Shells,
    store::context::{Facts, Parent, snapshot},
};

pub(super) mod cache;
use cache::Cache;

pub(super) type Contexts = Cache<(u64, u64), SessionContext>;
pub(super) type Images = Cache<(), OmittedImages>;

#[derive(PartialEq)]
pub(super) struct Identity {
    state: Option<db::SessionStateId>,
    root: Option<String>,
}

/// A row of a session that shows its identity.
pub(super) trait Identified: Send + Sized + 'static {
    fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<Self>>;
    /// The ID of the latest state and the ID of its root row.
    fn identity(&self) -> (Option<&db::SessionStateId>, Option<&str>);
}

impl Identified for db::SessionPageFacts {
    fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<Self>> {
        db.session_page(sid)
    }

    fn identity(&self) -> (Option<&db::SessionStateId>, Option<&str>) {
        (self.state_id.as_ref(), self.root_id.as_deref())
    }
}

impl Identified for db::SessionScope {
    fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<Self>> {
        db.session_scope(sid)
    }

    fn identity(&self) -> (Option<&db::SessionStateId>, Option<&str>) {
        (self.state_id.as_ref(), self.root_id.as_deref())
    }
}

impl Identity {
    fn of(row: &impl Identified) -> Self {
        let (state, root) = row.identity();
        Self {
            state: state.cloned(),
            root: root.map(str::to_owned),
        }
    }
}

/// The identity of each session that has a cache. Only the store thread changes it.
#[derive(Clone, Default)]
pub(super) struct Identities(Arc<Lock<BTreeMap<String, Identity>>>);

impl Identities {
    /// True when `row` shows the identity that the store thread saw last.
    pub(super) fn has(&self, sid: &str, row: &impl Identified) -> bool {
        self.0
            .lock()
            .get(sid)
            .is_some_and(|known| (known.state.as_ref(), known.root.as_deref()) == row.identity())
    }
}

#[derive(Clone, Default)]
pub(super) struct Public(Arc<Mutex<Cache<(), PublicFacts>>>);

impl Public {
    fn lock(&self) -> MutexGuard<'_, Cache<(), PublicFacts>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn remove(&self, sid: &str) {
        self.lock().remove(sid);
    }
}

#[cfg(test)]
pub(super) mod shell_tests;

#[derive(Clone, Default)]
pub(super) struct ShellSamples(Arc<Mutex<Cache<(), Shells>>>);

impl ShellSamples {
    fn lock(&self) -> MutexGuard<'_, Cache<(), Shells>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    pub(super) fn remove(&self, sid: &str) {
        self.lock().remove(sid);
    }

    pub(super) fn current(&self, sid: &str) -> Shells {
        self.lock().get(sid, (), Instant::now()).unwrap_or_default()
    }
}

impl NativeStore {
    pub(crate) fn set_session_shells(&self, sid: &str, shells: &Shells) {
        if shells.rows.is_empty() {
            self.shells.remove(sid);
            return;
        }
        let mut cache = self.shells.lock();
        let now = Instant::now();
        if cache.touch(sid, (), now) != Some(shells) {
            cache.replace(sid, (), shells.clone(), now);
        }
    }

    pub(crate) fn set_session_public(&self, sid: &str, facts: PublicFacts) {
        if facts == PublicFacts::default() {
            self.public.remove(sid);
        } else {
            self.public.lock().put(sid, (), facts, Instant::now());
        }
    }

    pub(crate) fn session_utilization(&self, sid: String) -> StoreFuture<'_, Option<Utilization>> {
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
                && let Some(usage) = &mut view.session_utilization
                && usage.stale == Some(true)
                && w.db.context_revision(sid)? == Some(revision)
            {
                usage.projected_input_tokens = Some(tokens);
                w.contexts.put(sid, revision, view, Instant::now());
            }
            Ok(())
        })
    }

    pub(crate) fn save_pressure(
        &self,
        run: vis_engine::driver::Run,
        measurement: Utilization,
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

fn utilization(db: &dyn db::Store, sid: &str) -> db::Result<Option<Utilization>> {
    let pressure = db.session_pressure(sid)?;
    let measured = match pressure.measurement {
        Some(saved) => Some(saved),
        None => db.session_last_measurement(sid)?.and_then(last_step),
    };
    if pressure.stale {
        return Ok(Some(Utilization {
            stale: Some(true),
            ..measured.unwrap_or_default()
        }));
    }
    Ok(measured)
}

fn last_step((tokens, health): (i64, StoredHealth)) -> Option<Utilization> {
    Some(Utilization {
        latest_measured_input_tokens: u64::try_from(tokens).ok(),
        model_input_limit: Some(health.model_input_limit?),
        auto_compress_above: Some(health.budget_tokens?),
        ..Utilization::default()
    })
}

fn read(db: &dyn db::Store, sid: &str) -> db::Result<Option<(Identity, SessionContext)>> {
    let Some(page) = db.session_page(sid)? else {
        return Ok(None);
    };
    check_page(&page)?;
    let measured = utilization(db, sid)?;
    let last = db.session_context_tail(sid)?;
    let scope = last
        .as_ref()
        .map_or((1, 1), |tip| (tip.position.max(1), tip.iteration));
    let mut view = snapshot(Facts {
        sid,
        channel: &page.session.channel,
        root: page.root.as_deref(),
        parent: page.agent.as_ref().map(|child| Parent {
            leader: &child.leader_id,
            id: &child.parent_id,
            team: &child.team_id,
        }),
        scope,
        goal: page.session.goal.as_ref(),
    });
    view.session_utilization = measured;
    Ok(Some((Identity::of(&page), view)))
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
            .and_then(|view| view.session_utilization.as_ref()?.projected_input_tokens))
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
        self.observed(sid)
    }

    /// Read the row of a session and observe its identity.
    pub(super) fn observed<R: Identified>(&mut self, sid: &str) -> db::Result<Option<R>> {
        let row = R::read(&*self.db, sid)?;
        match &row {
            Some(row) if self.identities.has(sid, row) => {}
            Some(row) => self.observe_identity(sid, Identity::of(row)),
            None => self.forget_context(sid),
        }
        Ok(row)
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

    fn core_context(&mut self, sid: &str) -> db::Result<Option<SessionContext>> {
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

    pub(super) fn set_omitted_images(&mut self, sid: &str, images: OmittedImages) {
        self.prime_identity(sid);
        self.omitted.put(sid, (), images, Instant::now());
    }

    pub(super) fn expire_contexts(&mut self) {
        let now = Instant::now();
        self.contexts.expire(now);
        self.omitted.expire(now);
        self.public.lock().expire(now);
        self.shells.lock().expire(now);
    }

    pub(super) fn session_context(&mut self, sid: &str) -> db::Result<Option<SessionContext>> {
        let Some(mut view) = self.core_context(sid)? else {
            return Ok(None);
        };
        view.session_apps = self.views.app_notes(sid)?.1;
        view.session_omitted_images = self.omitted.get(sid, (), Instant::now());
        // Collect samples before the worker can switch to another session state.
        let public = self.public.lock().get(sid, (), Instant::now());
        let PublicFacts {
            env,
            access,
            council,
        } = public.unwrap_or_default();
        view.session_env = env;
        view.session_access = access;
        view.session_council = council;
        let Shells { rows, more } = self.shells.current(sid);
        view.session_shells = rows;
        view.session_more_shells = more;
        Ok(Some(view))
    }
}

/// Add what only the file system knows. The host does not look into the folder of a member.
pub(super) fn overlay_root(view: &mut SessionContext, is_member: bool) {
    let Some(root) = &view.session_root else {
        return;
    };
    let kind = if is_member {
        VersionControlKind::None
    } else {
        let kind = crate::host::vc::vcs_kind(root);
        let home = std::env::var_os("HOME").map(PathBuf::from);
        view.session_root = Some(home_relative(Path::new(root), home.as_deref()));
        kind
    };
    view.session_vc = Some(VersionControl { kind });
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
pub(super) fn no_images() -> OmittedImages {
    OmittedImages {
        items: Vec::new(),
        meaning: "left out".into(),
        recover: "look again".into(),
    }
}

/// What a worker on Linux in a jail publishes.
#[cfg(test)]
pub(super) fn linux_facts() -> PublicFacts {
    use vis_contract::context::{Access, AccessChangesRequire, Environment, Host, Spaces};
    PublicFacts {
        env: Some(Environment::new(Host {
            os: "linux".into(),
            shell: None,
        })),
        access: Some(Access {
            is_jailed: true,
            changes_require: AccessChangesRequire::Reload,
        }),
        council: Some(Spaces {
            space_ids: vec!["team".into()],
        }),
    }
}

#[cfg(test)]
mod revision_tests {
    use super::*;

    thread_local! {
        static WRITES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    fn root(view: Option<SessionContext>) -> Option<String> {
        view?.session_root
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
                    assert_eq!(root(w.core_context(&sid)?), Some("/work/1".into()));
                }
                assert_eq!(w.contexts.builds, 2);

                w.db.session_change_root(&sid, "/changed")?;
                WRITES.set(10);
                let err = w.core_context(&sid).unwrap_err();
                assert!(err.to_string().contains("changed"));
                assert_eq!(w.contexts.builds, 5);
                WRITES.set(0);
                assert_eq!(root(w.core_context(&sid)?), Some("/work/8".into()));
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
                w.set_omitted_images(sid, no_images());
                WRITES.set(10);
                let err = w.core_context(sid).unwrap_err();
                assert!(err.to_string().contains("changed"));
                assert_eq!(w.contexts.builds, 3);
                assert!(w.omitted.get(sid, (), Instant::now()).is_some());
                WRITES.set(0);
                assert!(w.core_context(sid)?.is_none());
                assert!(w.omitted.get(sid, (), Instant::now()).is_none());

                WRITES.set(1);
                assert_eq!(root(w.core_context(sid)?), Some("/other".into()));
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
    use vis_contract::folds::Intent;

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
                let fold = Intent::default();
                let saved = w.db.append_fold(&turn_id, &run_id, (0, 0), &[], &fold)?;
                assert!(saved.is_some());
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
            view().await.unwrap().unwrap().session_utilization,
            Some(Utilization {
                stale: Some(true),
                projected_input_tokens: Some(42),
                ..Utilization::default()
            })
        );
        store
            .call(|w| {
                w.contexts = Default::default();
                Ok(())
            })
            .await
            .unwrap();
        assert_eq!(
            view().await.unwrap().unwrap().session_utilization,
            Some(Utilization {
                stale: Some(true),
                ..Utilization::default()
            })
        );
        let fresh = Utilization {
            latest_measured_input_tokens: Some(45),
            ..Utilization::default()
        };
        assert!(
            store
                .save_pressure(run.clone(), fresh.clone())
                .await
                .unwrap()
        );
        store.project_input(run, 99).await.unwrap();
        assert_eq!(
            view().await.unwrap().unwrap().session_utilization,
            Some(fresh)
        );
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
                let measurement = Utilization {
                    latest_measured_input_tokens: Some(42_000),
                    ..Utilization::default()
                };
                assert!(w.db.save_pressure(&turn, &state, &measurement)?);
                let fold = Intent::default();
                let saved = w.db.append_fold(&turn, &state, (0, 0), &[], &fold)?;
                assert!(saved.is_some());
                Ok(sid)
            })
            .await
            .unwrap();
        let view = || store.session_context(sid.clone());
        let first = view().await.unwrap().unwrap();
        assert!(first.session_shells.is_empty());
        let restored = store.session_utilization(sid.clone()).await.unwrap();
        assert_eq!(first.session_utilization, restored);
        assert_eq!(
            restored,
            Some(Utilization {
                latest_measured_input_tokens: Some(42000),
                stale: Some(true),
                ..Utilization::default()
            })
        );
        let live = shell_tests::sample("live", "make");
        let publisher = store.clone();
        thread::scope(|scope| {
            scope.spawn(|| {
                publisher.set_session_shells(&sid, &live);
            });
        });
        drop(publisher);
        let shells = view().await.unwrap().unwrap().session_shells;
        assert_eq!(shells, live.rows);
        let facts = linux_facts();
        store.set_session_public(&sid, facts.clone());
        let id = sid.clone();
        store
            .call(move |w| {
                w.set_omitted_images(&id, no_images());
                w.views.note(&id, "page", None, Some("fresh".into()))?;
                Ok(())
            })
            .await
            .unwrap();
        let warm = view().await.unwrap().unwrap();
        assert_eq!(warm.session_id, sid.as_str().into());
        assert_eq!(warm.session_env, facts.env);
        assert_eq!(warm.session_access, facts.access);
        assert_eq!(warm.session_council, facts.council);
        assert_eq!(warm.session_apps[0].agent_note, "fresh");
        assert_eq!(warm.session_omitted_images, Some(no_images()));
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
        assert_eq!(changed.session_root.as_deref(), Some("/changed"));
        assert_eq!(changed.session_council, None);
        assert_eq!(changed.session_access, None);
        store.set_session_shells(&sid, &Default::default());
        assert!(view().await.unwrap().unwrap().session_shells.is_empty());
        store.set_session_shells(&sid, &live);
        store.set_session_public(&sid, facts);
        store.session_delete(sid.clone()).await.unwrap();
        assert_eq!(store.shells.current(&sid), Shells::default());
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
                request_health: Some(StoredHealth {
                    model_input_limit: Some(1_000_000),
                    budget_tokens: Some(900_000),
                    ..StoredHealth::default()
                }),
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
        let measured = |tokens| Utilization {
            latest_measured_input_tokens: Some(tokens),
            model_input_limit: Some(1_000_000),
            auto_compress_above: Some(900_000),
            ..Utilization::default()
        };
        let prior = measured(380_291);
        let view = || read(&db, &sid).unwrap().unwrap().1;
        assert_eq!(view().session_utilization.as_ref(), Some(&prior));
        assert_eq!(utilization(&db, &sid).unwrap(), Some(prior));
        let current = measured(23_104);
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
        assert_eq!(view().session_utilization, Some(current));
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
