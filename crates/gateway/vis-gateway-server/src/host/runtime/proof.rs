//! Prove confined runtime behavior with installed packages.

use super::*;
use vis_gateway_core::Header;

mod reload_stress;

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "linux", target_os = "macos")
))]
#[tokio::test]
async fn a_legacy_target_is_checked_before_preparing_its_runtime() {
    const CHILD: &str = "VIS_TEST_LEGACY_TARGET";
    if env::var_os(CHILD).is_none() {
        let result = std::process::Command::new(env::current_exe().unwrap())
            .env(CHILD, "1")
            .arg("a_legacy_target_is_checked_before_preparing_its_runtime")
            .status()
            .unwrap();
        assert!(result.success());
        return;
    }
    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    fs::create_dir_all(&temp.0).unwrap();
    let home = temp.0.canonicalize().unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = Installed::discover(home.clone(), Default::default(), store).await;
    crate::server::identity::test_protect(home.clone());
    let error = host
        .prepare_session(NewSession {
            root: Some(home.display().to_string()),
            ..Default::default()
        })
        .await
        .unwrap_err();
    assert_eq!(error.kind(), "host/folders-closed");
    drop(host);
    worker.join().unwrap();
}

#[cfg(unix)]
mod session_launch {
    use super::*;
    use std::process::Command;
    use vis_contract::session_peer::{Codec, Limits};
    use vis_tools::worker::host::{
        LaunchPurpose, LaunchStdio, Launcher, WorkerProcess,
        session_peer::supervise::{Call, CallHandler, CallReply, EvalKey, Launch, Offer, Session},
    };

    struct Calls;

    impl CallHandler for Calls {
        fn invoke(&self, _: Call, _: CallReply) {}
        fn cancel(&self, _: EvalKey, _: u64) {}
    }

    #[derive(Default)]
    struct SpawnProbe(AtomicBool);

    impl Launcher for SpawnProbe {
        fn spawn(
            &self,
            mut command: Command,
            _: LaunchPurpose,
            _: LaunchStdio,
        ) -> io::Result<Box<dyn WorkerProcess>> {
            let mut child = command.spawn()?;
            self.0.store(true, Ordering::SeqCst);
            assert!(child.wait()?.success());
            Err(io::Error::other("probe completed before hello"))
        }
    }

    async fn assert_late_denial(
        store: &NativeStore,
        facts: &SessionFacts,
        scratch: &Path,
        change: impl FnOnce(),
    ) {
        // Both factories have already passed the early check when the change happens.
        check_open_project(store, facts.binding()).await.unwrap();
        let launch = |with_probe: &Arc<SpawnProbe>, before_spawn: &mut dyn FnMut()| {
            Session::launch(
                Launch {
                    generation: 1,
                    launcher: session_peer::live::fenced_launcher(with_probe.clone(), facts),
                    run_dir: scratch,
                    offer: Offer {
                        codec: Codec {
                            id: "launch-probe".into(),
                            version: 1,
                        },
                        features: vec![],
                        required_features: vec![],
                        limits: Limits::MAX,
                    },
                    calls: Arc::new(Calls),
                    retired: Arc::new(|_| {}),
                },
                || {
                    // On the real launch path, command construction precedes even
                    // queuing the private thread that calls Launcher::spawn.
                    before_spawn();
                    let mut command = Command::new("/bin/sh");
                    command.args(["-c", "exit 0"]);
                    Ok(command)
                },
            )
            .expect_err("the spawn probe never proceeds to hello")
        };
        let control = Arc::new(SpawnProbe::default());
        let result = launch(&control, &mut || {});
        assert!(
            control.0.load(Ordering::SeqCst),
            "control did not spawn: {result}"
        );

        let after_change = Arc::new(SpawnProbe::default());
        let mut change = Some(change);
        let result = launch(&after_change, &mut || change.take().unwrap()());
        assert!(change.is_none());
        assert!(
            !after_change.0.load(Ordering::SeqCst),
            "worker spawned after access changed: {result}"
        );
    }

    #[tokio::test]
    async fn worker_launch_rechecks_project_epoch_before_spawn() {
        let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let (_, facts) = project_block_facts(&store).await;
        assert_late_denial(&store, &facts, &temp.0, || {
            // Reopen the fence so an open/closed-only check cannot pass the test.
            drop(project_work::Fence::close(vec![facts.session.id.clone()]).unwrap());
        })
        .await;
        drop(store);
        worker.join().unwrap();
    }

    #[cfg(feature = "identity-bootstrap")]
    #[tokio::test]
    async fn worker_launch_rechecks_member_seat_before_spawn() {
        use vis_gateway_core::store::NewProject;

        let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
        let root = temp.0.join("people/bob/files");
        fs::create_dir_all(&root).unwrap();
        let root = root.canonicalize().unwrap();
        member::reserve(root.parent().unwrap().parent().unwrap()).unwrap();
        let db_path = temp.0.join("launch.mdb");
        let owner = {
            let db = vis_store_sqlite::SqliteStore::open(&db_path).unwrap();
            vis_store_sqlite::ownership::session::provision(&db, "bob").unwrap()
        };
        member::bind(&root, &owner).unwrap();
        let (store, opened, worker) =
            NativeStore::start(db_path.to_str().unwrap().into(), temp.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let project = store
            .project_create(NewProject {
                name: "Member launch probe".into(),
                owner_id: Some(owner.clone()),
                root: Some(root.to_str().unwrap().into()),
                color: None,
            })
            .await
            .unwrap();
        let facts = store
            .session_create(NewSession {
                owner: Some(owner.clone()),
                project_id: Some(project.id),
                ..Default::default()
            })
            .await
            .unwrap()
            .facts;

        assert_late_denial(&store, &facts, &temp.0, || {
            // Withdrawal of the folder is independent of whether the person is active.
            assert_eq!(
                member::forget_test_binding(&root).as_deref(),
                Some(owner.as_str())
            );
            assert!(crate::turns::has_access(Some(&owner)));
        })
        .await;

        member::bind(&root, &owner).unwrap();
        assert_late_denial(&store, &facts, &temp.0, || {
            member::end(&owner);
            assert!(!crate::turns::has_access(Some(&owner)));
        })
        .await;
        drop(store);
        worker.join().unwrap();
    }
}

#[tokio::test]
async fn a_direct_block_rejects_stale_project_facts_before_selecting_a_worker() {
    use crate::host::project_work::Fence;

    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let (store, opened, worker) = NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host =
        Arc::new(Installed::discover(temp.0.clone(), Default::default(), store.clone()).await);
    let made = store.session_create(NewSession::default()).await.unwrap();
    let sid = &made.facts.session.id;
    drop(Fence::close(vec![sid.clone()]).unwrap());

    let error = host
        .run_block(made.facts, "old-block".into(), "pass".into())
        .await
        .unwrap_err();
    assert_eq!(error.kind(), "session/project-changed");
    drop(host);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_direct_block_drops_pending_work_when_its_project_changes() {
    use crate::host::project_work::Fence;
    use tokio::sync::oneshot;

    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let (store, opened, worker) = NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let facts = store
        .session_create(NewSession::default())
        .await
        .unwrap()
        .facts;
    let (started, running) = oneshot::channel();
    let (release, held) = oneshot::channel::<()>();
    let block = direct_block::<(String, bool)>(&facts, async move {
        started.send(()).unwrap();
        held.await.unwrap();
        Ok(("old output".into(), false))
    });
    let close = async {
        running.await.unwrap();
        Fence::close(vec![facts.session.id.clone()]).unwrap()
    };
    let (result, _fence) = tokio::join!(tokio::time::timeout(Duration::from_secs(2), block), close);
    assert_eq!(
        result.unwrap().unwrap_err().kind(),
        "session/project-changed"
    );
    assert!(release.send(()).is_err(), "the old work is still alive");
    drop(store);
    worker.join().unwrap();
}

async fn project_block_facts(store: &NativeStore) -> (String, SessionFacts) {
    use vis_contract::projects::NewProject;

    let project = store
        .project_create(NewProject {
            root: Some(
                env::temp_dir()
                    .canonicalize()
                    .unwrap()
                    .display()
                    .to_string(),
            ),
            name: "Project".into(),
            ..Default::default()
        })
        .await
        .unwrap();
    let facts = store
        .session_create(NewSession {
            project_id: Some(project.id.clone()),
            ..Default::default()
        })
        .await
        .unwrap()
        .facts;
    (project.id, facts)
}

#[tokio::test]
async fn a_direct_block_acknowledges_cleanup_before_the_project_is_archived() {
    use tokio::sync::oneshot;
    use vis_contract::projects::ProjectPatch;

    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let (store, opened, worker) = NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (project_id, facts) = project_block_facts(&store).await;
    let (started, running) = oneshot::channel();
    let (release, held) = oneshot::channel::<()>();
    {
        let mut block = std::pin::pin!(direct_block::<(String, bool)>(&facts, async move {
            started.send(()).unwrap();
            held.await.unwrap();
            Ok(("old output".into(), false))
        }));
        tokio::select! {
            result = &mut block => panic!("Block ended before the project change: {result:?}"),
            result = running => result.unwrap(),
        }
        let mut archive = store.project_patch(
            project_id,
            ProjectPatch {
                archived: Some(true),
                ..Default::default()
            },
        );
        // Keep the block unpolled while the patch closes its fence.
        tokio::time::timeout(Duration::from_secs(2), async {
            tokio::select! {
                () = project_work::changed(&facts.session.id, facts.project_epoch) => {},
                result = &mut archive => panic!("Archive ended before the block acknowledged: {result:?}"),
            }
        })
        .await
        .unwrap();
        assert!(
            tokio::time::timeout(Duration::from_millis(100), &mut archive)
                .await
                .is_err(),
            "The archive did not wait for the block to acknowledge cleanup"
        );
        assert_eq!(block.await.unwrap_err().kind(), "session/project-changed");
        assert!(release.send(()).is_err(), "The old work is still alive");
        tokio::time::timeout(Duration::from_secs(2), archive)
            .await
            .unwrap()
            .unwrap()
            .unwrap();
    }
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_direct_block_without_an_acknowledgement_prevents_the_archive() {
    use vis_contract::projects::ProjectPatch;
    use vis_gateway_core::store::StoreError;

    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let (store, opened, worker) = NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (project_id, facts) = project_block_facts(&store).await;
    let starting = project_work::DirectBlock::begin(&facts).unwrap();
    let patch = ProjectPatch {
        archived: Some(true),
        ..Default::default()
    };
    let error = tokio::time::timeout(
        Duration::from_secs(12),
        store.project_patch(project_id.clone(), patch.clone()),
    )
    .await
    .unwrap()
    .unwrap_err();
    assert_eq!(error, StoreError::Failed);
    let project = store
        .project_get(project_id.clone())
        .await
        .unwrap()
        .unwrap();
    assert!(project.archived_at.is_none());

    drop(starting);
    let project = store
        .project_patch(project_id, patch)
        .await
        .unwrap()
        .unwrap();
    assert!(project.archived_at.is_some());
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_direct_block_discards_output_that_finishes_with_an_old_project_generation() {
    use crate::host::project_work::Fence;

    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let (store, opened, worker) = NativeStore::start(":memory:".into(), temp.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let facts = store
        .session_create(NewSession::default())
        .await
        .unwrap()
        .facts;
    let result = direct_block::<(String, bool)>(&facts, async {
        drop(Fence::close(vec![facts.session.id.clone()]).unwrap());
        Ok(("old output".into(), false))
    })
    .await;
    assert_eq!(result.unwrap_err().kind(), "session/project-changed");
    let fresh = store.session_get(facts.session.id).await.unwrap().unwrap();
    let response =
        direct_block::<(String, bool)>(&fresh, async { Ok(("new output".into(), false)) }).await;
    assert_eq!(response.unwrap(), ("new output".into(), false));
    drop(store);
    worker.join().unwrap();
}

#[test]
fn startup_deadline_is_visible_in_the_tool_result() {
    let cause = Fault {
        code: "runtime-timeout".into(),
        message: "Internal worker failure.".into(),
        data: None,
    };
    let error = start_fault("Worker hello", cause);
    assert_eq!(error.kind(), io::ErrorKind::TimedOut);
    assert!(error.to_string().contains("Worker hello (runtime-timeout)"));
    let result = failed_start(&error);
    assert!(result.is_timeout);
    assert_eq!(
        result.error.as_deref(),
        Some("Cannot start the confined session worker before its deadline.")
    );
    let other = failed_start(&io::Error::other("Internal worker failure."));
    assert!(!other.is_timeout);
    assert_eq!(
        other.error.as_deref(),
        Some("Cannot start the confined session worker.")
    );
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn installed_package(source: &Path, home: &Path) -> Arc<Package> {
    let target = Target::host().unwrap();
    let package = Package::read_at(source, target).unwrap();
    let descriptor = package.descriptor();
    let directory = home.join("runtimes").join(&descriptor.id);
    fs::create_dir_all(&directory).unwrap();
    let installed = directory.join(&descriptor.version);
    assert!(
        std::process::Command::new("cp")
            .arg("-Rp")
            .arg(source)
            .arg(&installed)
            .status()
            .unwrap()
            .success()
    );
    Arc::new(Package::read_at(&installed, target).unwrap())
}

#[test]
#[cfg(unix)]
#[ignore = "Needs the staged core session package"]
fn staged_upgrade_keeps_previous_release() {
    let source = PathBuf::from(env::var_os("VIS_TEST_SESSION_PACKAGE").unwrap());
    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let bundle = temp.0.join("bundle");
    let home = temp.0.join("home");
    let current = installed_package(&source, &bundle);
    let id = &current.descriptor().id;
    let previous = installed_package(&source, &home);
    let old = previous.root().with_file_name("0.6.31");
    if previous.root() != old {
        fs::rename(previous.root(), &old).unwrap();
    }
    let file = old.join("vis-runtime.json");
    let mut descriptor: Value = serde_json::from_slice(&fs::read(&file).unwrap()).unwrap();
    descriptor["version"] = json!("0.6.31");
    fs::write(&file, descriptor.to_string()).unwrap();
    fs::write(old.join("marker"), "previous").unwrap();
    assert!(stage_bundled(&bundle, &home, id).unwrap());
    assert!(!stage_bundled(&bundle, &home, id).unwrap());
    let installed = Package::discover_at(&home, Target::host().unwrap()).unwrap();
    assert_eq!(installed.len(), 1);
    assert_eq!(
        installed[0].descriptor().version,
        current.descriptor().version
    );
    assert!(!installed[0].root().join("marker").exists());
    assert_eq!(fs::read_to_string(old.join("marker")).unwrap(), "previous");
}

#[tokio::test]
#[cfg(unix)]
#[ignore = "Needs both staged session packages and jail resources"]
async fn staged_fallback_is_saved_only_for_new_extension_free_sessions() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = &temp.0;
    let primary = installed_package(&path("VIS_TEST_PRIMARY_PACKAGE"), home);
    let portable = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), home);
    // Make the installed system version insufficient without changing the host.
    let file = primary.root().join("vis-runtime.json");
    let mut descriptor: Value = serde_json::from_slice(&fs::read(&file).unwrap()).unwrap();
    descriptor["interpreter"]["min_version"] = json!("999.0");
    fs::write(file, descriptor.to_string()).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut host = Installed::discover(home.clone(), Default::default(), store).await;
    host.resources = Some(path("VIS_GATEWAY_RESOURCES"));
    host.resources_error = None;
    let request = || NewSession {
        extensions: Some(vec![]),
        ..Default::default()
    };
    let id = primary.descriptor().id.clone();
    let alternative = &portable.descriptor().id;
    let default = host.prepare_session(NewSession::default()).await.unwrap();
    assert_eq!(default.runtime_id.as_ref(), Some(alternative));
    fs::create_dir_all(home.join("extensions")).unwrap();
    fs::write(home.join("extensions/tool.py"), "").unwrap();
    let selected = host.prepare_session(request()).await.unwrap();
    assert_eq!(selected.runtime_id.as_ref(), Some(alternative));
    assert!(host.prepare_session(NewSession::default()).await.is_err());
    assert!(
        host.prepare_session(NewSession {
            extensions: Some(vec!["tool".into()]),
            ..Default::default()
        })
        .await
        .is_err()
    );
    assert!(
        host.prepare_session(NewSession {
            runtime_id: Some(id),
            ..request()
        })
        .await
        .is_err()
    );
    host.configuration.files = Arc::new(crate::config::NativeConfigFiles::default());
    host.configuration.paths.home = home.to_str().unwrap().into();
    fs::write(
        home.join("config.yml"),
        format!("runtime: {}\n", primary.descriptor().id),
    )
    .unwrap();
    assert!(host.prepare_session(request()).await.is_err());
    drop(host);
    worker.join().unwrap();
}

#[tokio::test]
#[ignore = "Needs a released runtime package and staged jail resources"]
async fn restored_session_loads_providers_from_its_new_root() {
    use vis_gateway_core::{
        Gateway, Ports,
        ports::Readiness,
        services::{Services, SnapshotImport, Snapshots},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let temp = Scratch(
        env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(NativeRandom.uuid().unwrap()),
    );
    let home = temp.0.join("state");
    let project = temp.0.join("project");
    let package = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), &home);
    let extensions = project.join(".vis/extensions");
    fs::create_dir_all(&extensions).unwrap();
    // A project whose extensions offer no provider.
    let plain = temp.0.join("plain");
    fs::create_dir_all(plain.join(".vis/extensions")).unwrap();
    fs::write(
        plain.join(".vis/extensions/plain.py"),
        r#"from blockether.vis import Plugin
ext = Plugin("plain-proof", description="No provider.")

def hello() -> str:
    """Say hello."""
    return "hello"

ext.expose(hello, name="hello")
"#,
    )
    .unwrap();
    fs::write(extensions.join("provider.py"), r#"from blockether.vis import Plugin
from blockether.vis.providers import ProviderPreset
ext = Plugin("restore-proof", description="Restore proof.")

@ext.provider("restore-proof", "Restore proof", preset=ProviderPreset(default_models=["proof-model"]))
def token():
    return None
"#).unwrap();
    let path_db = home.join("vis.mdb");
    #[cfg(feature = "identity-bootstrap")]
    let member = {
        use vis_store::SessionStore as _;
        let db = vis_store_sqlite::SqliteStore::open(&path_db).unwrap();
        let bob = vis_store_sqlite::ownership::session::provision(&db, "bob").unwrap();
        db.session_create(&vis_store::NewSession {
            root: project.to_string_lossy().into_owned(),
            owner_id: Some(bob),
            claimed: Some(true),
            ..Default::default()
        })
        .unwrap()
    };
    let (store, opened, worker) =
        NativeStore::start(path_db.to_string_lossy().into_owned(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gw = Arc::new(Gateway::with_services(
        vis_gateway_core::Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            ..Default::default()
        },
    ));
    let mut host = Installed {
        store: store.clone(),
        home: home.clone(),
        configuration: Default::default(),
        packages: vec![Arc::clone(&package)],
        _runtime_store: None,
        resources: Some(path("VIS_GATEWAY_RESOURCES")),
        resources_error: None,
        active_prompts: Default::default(),
        setting_catalogs: Default::default(),
        shell_states: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        shell_news: Default::default(),
        resource_cache: Default::default(),
        gateway: Lock::new(Arc::downgrade(&gw)),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    };
    host.configuration.files = Arc::new(crate::config::NativeConfigFiles::default());
    host.configuration.paths.home = home.to_string_lossy().into_owned();
    let host = Arc::new(host);
    let made = store
        .session_create(NewSession {
            runtime_id: Some(package.descriptor().id.clone()),
            ..Default::default()
        })
        .await
        .unwrap();
    let limit = 1024 * 1024;
    let bytes = store
        .export(made.facts.session.id, limit, "proof".into(), String::new())
        .await
        .unwrap()
        .unwrap();
    let (facts, created) = store
        .import(
            bytes,
            limit,
            SnapshotImport {
                root: Some(project.to_string_lossy().into_owned()),
                space_id: None,
                key: None,
            },
        )
        .await
        .unwrap();
    assert!(created);
    Box::pin(async {
        let lease = host
            .provider_scope(&facts.session.id, false)
            .await
            .unwrap()
            .expect("Bind the restored session root");
        assert_eq!(lease.ids().collect::<Vec<_>>(), ["restore-proof"]);
        assert_eq!(host.extension_scopes.counts().0, 1);
        // Listing providers of a session without one starts no worker.
        let plain = store
            .session_create(NewSession {
                runtime_id: Some(package.descriptor().id.clone()),
                root: Some(plain.to_string_lossy().into_owned()),
                ..Default::default()
            })
            .await
            .unwrap();
        let none = host
            .provider_scope(&plain.facts.session.id, false)
            .await
            .unwrap();
        assert!(none.is_none());
        assert_eq!(host.extension_scopes.counts().0, 1);
        // A turn loads the scope once, without a separate review first.
        let turn = host
            .provider_scope(&plain.facts.session.id, true)
            .await
            .unwrap();
        assert!(turn.is_some());
        assert_eq!(host.extension_scopes.counts().0, 2);
        // A new root releases the scope while a turn loads it. The turn goes on.
        {
            let sid = &plain.facts.session.id;
            host.release_extension_session(sid).await;
            let held = host.extension_scopes.loading.lock(sid).await;
            let release = async {
                while !host.provider_scopes.is_loading(sid) {
                    tokio::task::yield_now().await;
                }
                host.provider_scopes.release(sid);
                drop(held);
            };
            // Another request waits first. The load that ends keeps its catalog.
            let root = plain.facts.root.as_ref().map(PathBuf::from);
            let sources = ConfigSources::default();
            let other = host.extension_scope(sid, root, sources, package.clone());
            let load = host.provider_scope(sid, true);
            let (other, loaded, ()) = tokio::join!(other, load, release);
            assert!(loaded.unwrap().is_some());
            assert!(other.unwrap().workers.is_active());
            assert!(!host.provider_scopes.is_loading(sid));
            assert_eq!(host.extension_scopes.counts().0, 2);

            // The root changes before the load begins, but after it read the old one.
            let old = PathBuf::from(plain.facts.root.as_deref().unwrap());
            let next = old.join("next");
            fs::create_dir_all(next.join(".vis/extensions")).unwrap();
            host.release_extension_session(sid).await;
            let held = host.provider_scopes.loading.lock(sid).await;
            let change = async {
                tokio::time::sleep(Duration::from_millis(200)).await;
                let root = next.to_string_lossy().into_owned();
                store.session_change_root(sid.clone(), root).await.unwrap();
                host.release_extension_session(sid).await;
                drop(held);
            };
            let (loaded, ()) = tokio::join!(host.provider_scope(sid, true), change);
            assert!(loaded.unwrap().is_some());
            let next = next.canonicalize().unwrap();
            assert_eq!(host.provider_scopes.root_of(sid), Some(next.clone()));

            // The release came before the load kept the catalog of the old root.
            // The new root has no extension, so nothing else would discard it.
            let bare = old.join("bare");
            fs::create_dir_all(&bare).unwrap();
            host.release_extension_session(sid).await;
            let held = host.extension_scopes.loading.lock(sid).await;
            let change = async {
                while !host.provider_scopes.is_loading(sid) {
                    tokio::task::yield_now().await;
                }
                tokio::time::sleep(Duration::from_millis(200)).await;
                let root = bare.to_string_lossy().into_owned();
                store.session_change_root(sid.clone(), root).await.unwrap();
                host.provider_scopes.release(sid);
                drop(held);
            };
            let (loaded, ()) = tokio::join!(host.provider_scope(sid, true), change);
            assert!(loaded.unwrap().is_none());
            assert_eq!(host.extension_scopes.counts().0, 1);
            let root = next.to_string_lossy().into_owned();
            store.session_change_root(sid.clone(), root).await.unwrap();
            assert!(host.provider_scope(sid, true).await.unwrap().is_some());
            assert_eq!(host.extension_scopes.counts().0, 2);

            // The request that changes the root is cancelled before its release.
            host.release_extension_session(sid).await;
            let held = host.extension_scopes.loading.lock(sid).await;
            let change = async {
                while !host.provider_scopes.is_loading(sid) {
                    tokio::task::yield_now().await;
                }
                tokio::time::sleep(Duration::from_millis(200)).await;
                let root = old.to_string_lossy().into_owned();
                store.session_change_root(sid.clone(), root).await.unwrap();
                drop(held);
            };
            let (loaded, ()) = tokio::join!(host.provider_scope(sid, true), change);
            assert!(loaded.unwrap().is_some());
            assert_eq!(host.provider_scopes.root_of(sid), Some(old.clone()));
            // The load of the new root replaced the unused catalog of the old one.
            assert_eq!(host.extension_scopes.counts().0, 2);

            // To withdraw an old catalog leaves the new one of the same root.
            let root = Some(old.clone());
            let open = || host.extension_scope(sid, root.clone(), sources, package.clone());
            let before = open().await.unwrap();
            host.release_extension_session(sid).await;
            let after = open().await.unwrap();
            host.extension_scopes.withdraw(&before);
            assert!(after.workers.is_active());
            assert_eq!(host.extension_scopes.counts().0, 2);
            assert!(host.provider_scope(sid, true).await.unwrap().is_some());
        }
        // The same project gives a member no extension and starts no worker.
        #[cfg(feature = "identity-bootstrap")]
        {
            assert!(host.provider_scope(&member, true).await.unwrap().is_none());
            let catalog = host
                .extension_scope(
                    &member,
                    Some(project.clone()),
                    ConfigSources::default(),
                    package.clone(),
                )
                .await
                .unwrap();
            assert!(catalog.declarations.is_empty());
            assert_eq!(host.extension_scopes.counts().0, 2);
        }
        // The host reads no prompt file and no skill for a member. The project
        // is theirs, so a link in it could name files of the gateway owner.
        #[cfg(all(unix, feature = "identity-bootstrap"))]
        {
            let skill = temp.0.join("alice/skills/proof-skill");
            fs::create_dir_all(&skill).unwrap();
            fs::write(
                skill.join("SKILL.md"),
                "---\nname: proof-skill\ndescription: Skill of Alice.\n---\nSteps.\n",
            )
            .unwrap();
            std::os::unix::fs::symlink(temp.0.join("alice/skills"), project.join(".vis/skills"))
                .unwrap();
            fs::write(home.join("SYSTEM.md"), "HOME-PROMPT").unwrap();
            fs::write(temp.0.join("AGENTS.md"), "PARENT-GUIDANCE").unwrap();
            let bobs = store.session_get(member.clone()).await.unwrap().unwrap();
            assert!(bobs.is_member() && !facts.is_member());
            let mut seen = Vec::new();
            for facts in [&facts, &bobs] {
                let sources = ConfigSources::default();
                let (input, _) = host.prompt_guidance(facts, sources).await.unwrap();
                let input = format!("{input:?}");
                let (skills, _) = host.skills(facts).await.unwrap();
                // A block can run before the first turn sets the view.
                let gate = host.skill_gate(facts);
                let is_open = {
                    let view = gate.read().unwrap();
                    view.global || view.project
                };
                seen.push((
                    input.contains("HOME-PROMPT"),
                    input.contains("PARENT-GUIDANCE"),
                    skills.iter().any(|skill| skill.name == "proof-skill"),
                    is_open,
                ));
            }
            assert_eq!(
                seen,
                [(true, true, true, true), (false, false, false, false)]
            );
        }
        // A session that is gone opens nothing, also not the host scope.
        let gone = host
            .extension_scope(
                "00000000-0000-4000-8000-000000000000",
                Some(project.clone()),
                ConfigSources::default(),
                package.clone(),
            )
            .await;
        assert!(gone.is_err());
        assert_eq!(host.extension_scopes.counts().0, 2);
        // A session deleted while its load waits leaves no scope behind.
        let late = store
            .session_create(NewSession {
                runtime_id: Some(package.descriptor().id.clone()),
                root: Some(project.to_string_lossy().into_owned()),
                ..Default::default()
            })
            .await
            .unwrap()
            .facts
            .session
            .id;
        let turn = host.extension_scopes.loading.lock(&late).await;
        let load = host.extension_scope(
            &late,
            Some(project.clone()),
            ConfigSources::default(),
            package.clone(),
        );
        let delete = async {
            // The load reaches the lock before the row goes away.
            tokio::time::sleep(Duration::from_millis(200)).await;
            store.session_delete(late.clone()).await.unwrap();
            drop(turn);
        };
        let (loaded, ()) = tokio::join!(load, delete);
        assert!(loaded.is_err());
        assert_eq!(host.extension_scopes.counts().0, 2);
        // A block of a member reads no setting from the project, and leaves the
        // masking of the gateway alone.
        #[cfg(feature = "identity-bootstrap")]
        {
            // The owner decides the sandbox: this folder is not reserved for members.
            let grant =
                |sid: String| crate::host::files::grant(&host.store, &host.configuration, sid);
            assert!(grant(facts.session.id.clone()).await.is_ok());
            assert_eq!(grant(member.clone()).await.err().unwrap().status, 403);
            let bobs = store.session_get(member.clone()).await.unwrap().unwrap();
            // The orphaned session is refused before a worker can even be selected.
            let error = host.worker(&bobs, "proof", None, None).await.err().unwrap();
            assert_eq!(
                (error.status, error.kind()),
                (409, "session/project-changed")
            );
            // A reserved folder is open only for the member that the host gave it to.
            let owner = bobs.session.owner_id.clone().unwrap();
            let people = fs::canonicalize(&temp.0).unwrap().join("people");
            let place = |name: &str| {
                let folder = people.join(name).join("files");
                fs::create_dir_all(&folder).unwrap();
                folder
            };
            let (own, foreign, free) = (place("bob"), place("eve"), place("free"));
            member::reserve(&people).unwrap();
            member::bind(&own, &owner).unwrap();
            member::bind(&foreign, "eve").unwrap();
            let opens = |root: &Path| {
                let mut facts = bobs.clone();
                facts.root = Some(root.to_string_lossy().into_owned());
                check_member_root(facts.binding()).is_ok()
            };
            assert_eq!(
                [&own, &foreign, &free].map(|root| opens(root)),
                [true, false, false]
            );
            // The project file picks the runtime of the owner, never of a member.
            fs::write(project.join("vis.yml"), "runtime: missing-runtime\n").unwrap();
            let bob = store.session_get(member.clone()).await.unwrap().unwrap();
            let new = |owner: Option<String>| NewSession {
                owner,
                root: Some(project.to_string_lossy().into_owned()),
                ..Default::default()
            };
            assert!(host.prepare_session(new(None)).await.is_err());
            // The gateway owner starts nothing in the folder of a member.
            let taken = NewSession {
                root: Some(own.to_string_lossy().into_owned()),
                ..new(None)
            };
            let error = host.prepare_session(taken).await.unwrap_err();
            assert_eq!(error.status, 403);
            let owner = bob.session.owner_id;
            let ready = host.prepare_session(new(owner.clone())).await.unwrap();
            assert_eq!(ready.owner, owner);
            assert!(ready.model.is_none());
            let manifest = json!({"extensions": [{
                "name": "notes", "description": "Notes", "alias": "notes",
                "symbols": [{
                    "name": "notes.last", "tag": "observation", "hidden": false,
                    "doc": "The last note.", "varargs": false, "params": [],
                    "contract": {
                        "version": 1, "name": "notes.last", "tag": "observation",
                        "description": "The last note.", "signature": "()", "parameters": [],
                        "returns": {"kind": "scalar", "name": "str"}
                    }
                }]
            }]});
            let manifest = vis_gateway_core::extensions::client::Manifest::check(manifest);
            let extended = NewSession {
                client_extensions: Some(manifest.unwrap()),
                ..new(owner)
            };
            let error = host.prepare_session(extended).await.unwrap_err();
            assert_eq!(error.status, 403);
            fs::write(project.join("vis.yml"), "agent_name: From project\n").unwrap();
            use vis_gateway_core::store::{NewProject, NewSession, ProjectPatch};
            let owner = bobs.session.owner_id.clone();
            let personal = store
                .project_create(NewProject {
                    name: "Personal".into(),
                    owner_id: owner.clone(),
                    root: Some(own.to_string_lossy().into_owned()),
                    color: None,
                })
                .await
                .unwrap();
            let made = store
                .session_create(NewSession {
                    owner,
                    project_id: Some(personal.id.clone()),
                    ..Default::default()
                })
                .await
                .unwrap();
            fs::write(own.join("vis.yml"), "agent_name: From project\n").unwrap();
            let bobs = store
                .session_get(made.facts.session.id.clone())
                .await
                .unwrap()
                .unwrap();
            let mut seen = Vec::new();
            for facts in [&bobs, &facts] {
                let sid = &facts.session.id;
                gw.set_secrets_redact(false);
                gw.secrets().lock().set_jailed(sid, true);
                let block = host.worker(facts, "proof", None, None).await.unwrap();
                let (_, config, _) = block.unwrap().block_inputs().await.unwrap();
                seen.push((
                    config.raw()["agent_name"].as_str().map(str::to_owned),
                    gw.secrets_redact(),
                    gw.secrets().lock().is_jailed(sid),
                ));
            }
            let project = Some("From project".to_owned());
            assert_eq!(seen, [(None, false, true), (project, true, false)]);
            let mut taken = facts.clone();
            taken.root = Some(own.to_string_lossy().into_owned());
            assert!(host.worker(&taken, "proof", None, None).await.is_err());
            // A stored project can still name the folder: its files stay closed.
            let paths = vis_config::ConfigPaths {
                root: taken.root,
                ..host.configuration.paths.clone()
            };
            let files = host.configuration.files.clone();
            let read = Config::read(files, paths, ConfigSources::default()).await;
            assert!(read.unwrap().raw()["agent_name"].is_null());
            // A worker that runs already takes no block after its project closed.
            let (turn, definition, ..) = host
                .tool(&made.facts, "turn", None, None)
                .await
                .unwrap()
                .unwrap();
            let mut ran = Vec::new();
            for index in 0..2 {
                let call = Invocation {
                    run: Run {
                        session_id: made.facts.session.id.clone(),
                        turn_id: "turn".into(),
                        run_id: "run".into(),
                    }
                    .into(),
                    iteration: index,
                    index: 0,
                    call: vis_llm_providers::canonical::ToolCall {
                        id: format!("call-{index}"),
                        name: definition.name.clone(),
                        input: Value::Null,
                    },
                    source: "print('ran here')".into(),
                    provider: None,
                };
                let result = turn.evaluate(call, None).await;
                ran.push((
                    result.stdout.is_some_and(|text| text.contains("ran here")),
                    result.error.is_some(),
                ));
                let patch = ProjectPatch {
                    archived: Some(true),
                    ..Default::default()
                };
                store
                    .project_patch(personal.id.clone(), patch)
                    .await
                    .unwrap();
            }
            assert_eq!(ran, [(true, false), (false, true)]);
        }
    })
    .await;
    drop(host);
    drop(gw);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn discovered_project_extensions_refuse_client_collisions_before_session_create() {
    check_client_collisions().await;
}

async fn check_client_collisions() {
    use crate::server::{NativeClock, NativeSessionHost, NativeSpawner};
    use vis_gateway_core::{
        Body, Config, Gateway, Ports, Request, ports::Readiness, services::Services,
    };

    let source = PathBuf::from(env::var_os("VIS_TEST_SESSION_PACKAGE").unwrap());
    let scratch = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = scratch.0.join("state");
    let root = scratch.0.join("project");
    let sources = root.join(".vis/extensions");
    disable_compiler_workers(&home, &[]);
    let runtime = installed_package(&source, &home);
    fs::create_dir_all(&sources).unwrap();
    fs::write(
        sources.join("greeting.py"),
        r#"from blockether import vis
ext = vis.Plugin("greeting", description="A loose greeting.", prompt="Use greet.")
async def greet() -> str:
    """Return a greeting."""
    return "hello"
ext.expose(greet, name="greet")
"#,
    )
    .unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let id = runtime.descriptor().id.clone();
    let host = Arc::new(Installed {
        home,
        store: store.clone(),
        configuration: Default::default(),
        packages: vec![runtime],
        _runtime_store: None,
        resources: Some(PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").unwrap())),
        resources_error: None,
        active_prompts: Default::default(),
        setting_catalogs: Default::default(),
        shell_states: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        shell_news: Default::default(),
        resource_cache: Default::default(),
        gateway: Default::default(),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    });
    struct Offline;
    impl vis_gateway_core::services::Routing for Offline {
        fn default_model(
            &self,
        ) -> vis_gateway_core::services::ApiFuture<'_, vis_gateway_core::store::ModelPin> {
            Box::pin(async {
                Ok(vis_gateway_core::store::ModelPin {
                    provider: "offline".into(),
                    model: "local-test".into(),
                })
            })
        }
    }
    let gateway = Gateway::with_services(
        Config {
            token: "extension-conflict-test".into(),
            ..Default::default()
        },
        Ports {
            clock: Arc::new(NativeClock(Instant::now())),
            random: Arc::new(NativeRandom),
            spawner: Arc::new(NativeSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            routing: Arc::new(Offline),
            sessions: Arc::new(NativeSessionHost {
                runtime: Some(host),
                ..Default::default()
            }),
            ..Default::default()
        },
    );
    async fn call(g: &Gateway, method: &str, path: &str, lease: &str, body: Value) -> (u16, Value) {
        let mut req = Request::new(method, path).with_body(vis_codec::json::to_vec(&body).unwrap());
        req.headers
            .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
        req.headers
            .insert(Header::Authorization, "Bearer extension-conflict-test");
        if !lease.is_empty() {
            req.headers.insert(Header::ClientId, lease.to_owned());
        }
        let reply = g.handle(req).await;
        let Body::Bytes(bytes) = reply.body else {
            panic!("expected a finite reply");
        };
        (reply.status, serde_json::from_slice(&bytes).unwrap())
    }
    let (status, client) = call(&gateway, "POST", "/v1/clients", "", json!({"name":"sdk"})).await;
    assert_eq!(status, 200, "{client}");
    let lease = client["client_id"].as_str().unwrap();
    let request = |name, tool| {
        json!({
            "runtime_id": id, "root": root, "client_extensions": {"extensions":[{
                "name": name, "alias":"app", "description":"Client tool.", "kind":"tools",
                "version":"1", "symbols":[{"name":tool,"tag":"observation","hidden":false,
                    "doc":"Look up a value.","params":[],"varargs":false,
                    "contract":{"version":1,"name":tool,"tag":"observation",
                        "description":"Look up a value.","signature":"()","parameters":[],
                        "returns":{"kind":"any","name":"Any"}}}]
            }]}
        })
    };
    for (name, tool, word) in [
        ("greeting", "lookup", "greeting"),
        ("client-tool", "greet", "greet"),
        ("client-tool", "edit", "edit"),
        ("client-tool", "task", "task.wait"),
        ("client-tool", "print", "print"),
    ] {
        let (status, reply) =
            call(&gateway, "POST", "/v1/sessions", lease, request(name, tool)).await;
        assert_eq!(status, 409, "{name}/{tool}: {reply}");
        assert_eq!(reply["error"]["type"], "client_extension_conflict");
        let message = reply["error"]["message"].as_str().unwrap();
        assert!(message.contains(&format!("`{word}`")), "{message}");
    }
    let (status, sessions) = call(
        &gateway,
        "GET",
        "/v1/sessions?include_empty=true",
        lease,
        Value::Null,
    )
    .await;
    assert_eq!(status, 200, "{sessions}");
    assert_eq!(sessions["sessions"], json!([]));
    drop(gateway);
    drop(store);
    worker.join().unwrap();
}

pub(crate) fn disable_compiler_workers(home: &Path, extra: &[&str]) {
    // Keep these packages out of the prompts and tool lists of the proofs.
    if let Some(target) = vis_contract::package::Target::host() {
        let base = home.join("extensions/.native").join(target.wire());
        for name in ["vis-lang-clojure", "vis-lang-rust"]
            .into_iter()
            .chain(extra.iter().copied())
        {
            let package = base.join(name);
            fs::create_dir_all(&package).unwrap();
            fs::write(package.join(".disabled"), []).unwrap();
        }
    }
}

const GUARD: &str = r#"from blockether import vis
from blockether.vis import hooks
ext = vis.Plugin("guard", description="Refuse a block.")
@ext.hook(when="before", op="py3")
def refuse(event):
    if "refuse-me" in event["args"][0]:
        return hooks.block("refused by VERSION")
"#;

const FRESH: &str = r#"from blockether import vis
ext = vis.Plugin("fresh", description="Added later.", prompt="Use hello to greet.")
async def hello() -> str:
    """Say hello."""
    return "hello from fresh"
ext.expose(hello, name="hello")
"#;

/// A reload in the middle of a turn ends the old hooks and tools as one unit. The next
/// block of the same turn uses the new files, and a removed extension does not come back.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn reload_gives_a_running_turn_the_new_extensions() {
    let store = Box::pin(reload_during_a_turn()).await;
    // Background tasks keep the store open until they stop.
    crate::server::stop_detached().await;
    store.join().unwrap();
}

async fn reload_during_a_turn() -> std::thread::JoinHandle<()> {
    /// The turn of this test is the active one.
    struct Active;
    impl vis_gateway_core::turns::Turns for Active {
        fn active_activation(&self, _: &str, activation: &str) -> bool {
            activation == "turn"
        }
    }
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let scratch = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = scratch.0.join("state");
    let root = scratch.0.join("project");
    let sources = root.join(".vis/extensions");
    let runtime = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), &home);
    disable_compiler_workers(&home, &[]);
    fs::create_dir_all(&sources).unwrap();
    let guard = sources.join("guard.py");
    let tool = package_tool(runtime.descriptor(), true, None)
        .unwrap()
        .0
        .name;
    let guard_text = |version| GUARD.replace("VERSION", version).replace("py3", &tool);
    fs::write(&guard, guard_text("v1")).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = Arc::new(vis_gateway_core::Gateway::with_services(
        Default::default(),
        vis_gateway_core::Ports {
            clock: Arc::new(crate::server::NativeClock(Instant::now())),
            random: Arc::new(NativeRandom),
            spawner: Arc::new(crate::server::NativeSpawner),
        },
        vis_gateway_core::ports::Readiness::Ready,
        vis_gateway_core::services::Services {
            store: Arc::new(store.clone()),
            turns: Arc::new(Active),
            ..Default::default()
        },
    ));
    let id = runtime.descriptor().id.clone();
    let host = Arc::new(Installed {
        home,
        store: store.clone(),
        configuration: Default::default(),
        packages: vec![runtime],
        _runtime_store: None,
        resources: Some(path("VIS_GATEWAY_RESOURCES")),
        resources_error: None,
        active_prompts: Default::default(),
        setting_catalogs: Default::default(),
        shell_states: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        shell_news: Default::default(),
        resource_cache: Default::default(),
        gateway: Lock::new(Arc::downgrade(&gateway)),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    });
    let facts = store
        .session_create(NewSession {
            runtime_id: Some(id),
            root: Some(root.to_string_lossy().into_owned()),
            ..Default::default()
        })
        .await
        .unwrap()
        .facts;
    let (turn, definition, ..) = host
        .tool(&facts, "turn", None, None)
        .await
        .unwrap()
        .unwrap();
    let scope = turn.scope.lock().clone();
    let errors = scope.catalog.iter().flat_map(|row| &row.failed);
    let errors: Vec<_> = errors.map(|row| row.error.clone()).collect();
    assert!(scope.catalog.is_some() && errors.is_empty(), "{errors:?}");
    drop(scope);
    let block = async |source: &str| {
        let run = vis_engine::driver::Run {
            session_id: facts.session.id.clone(),
            turn_id: "turn".into(),
            run_id: "turn".into(),
        };
        let call = vis_llm_providers::canonical::ToolCall {
            id: NativeRandom.uuid().unwrap(),
            name: definition.name.clone(),
            input: Value::Null,
        };
        let call = Invocation {
            run: run.into(),
            iteration: 1,
            index: 0,
            call,
            source: source.into(),
            provider: None,
        };
        let result = turn.evaluate(call, None).await;
        format!(
            "{}{}",
            result.stdout.unwrap_or_default(),
            result.error.unwrap_or_default()
        )
    };
    assert_eq!(block("kept = (n for n in [7])").await, "");
    let refused = block("print('refuse-me')").await;
    assert!(refused.contains("refused by v1"), "{refused}");

    fs::write(&guard, guard_text("v2")).unwrap();
    fs::write(sources.join("fresh.py"), FRESH).unwrap();
    host.reload_extensions(None, true).await.unwrap();
    let refused = block("print('refuse-me')").await;
    assert!(refused.contains("refused by v2"), "{refused}");
    let hello = block("print(await hello())").await;
    assert!(hello.contains("hello from fresh"), "{hello}");
    // No checkpoint can hold a generator: the same worker is still alive.
    assert_eq!(block("print(next(kept))").await.trim(), "7");

    // A reload that overlaps the hook or the worker never lets the block through.
    for wait in 0..12 {
        let reload = async {
            tokio::time::sleep(Duration::from_millis(wait * 15)).await;
            host.reload_extensions(None, true).await.unwrap();
        };
        let (refused, ()) = tokio::join!(block("print('refuse-me')"), reload);
        assert!(
            refused.contains("refused by v2") || refused.contains("The block did not run"),
            "{refused}"
        );
    }
    // The running block ends on the old code. The next block has the new one.
    assert_eq!(block("pass").await, "");
    let old = turn.extensions();
    let long = "import asyncio\nawait asyncio.sleep(2)\nprint(await hello())";
    let reload = async {
        tokio::time::sleep(Duration::from_millis(700)).await;
        let next = FRESH.replace("hello from fresh", "hello again");
        fs::write(sources.join("fresh.py"), next).unwrap();
        host.reload_extensions(None, true).await.unwrap();
        assert!(!old.is_revoked() && old.is_retired());
    };
    let (kept, ()) = tokio::join!(block(long), reload);
    assert!(kept.contains("hello from fresh"), "{kept}");
    assert!(old.is_revoked(), "the old workers did not stop");
    let hello = block("print(await hello())").await;
    assert!(hello.contains("hello again"), "{hello}");

    fs::remove_file(&guard).unwrap();
    host.reload_session(facts.session.id.clone()).await.unwrap();
    let ran = block("print('refuse-me')").await;
    assert_eq!(ran.trim(), "refuse-me");
    worker
}

/// An archived or deleted project ends the right of its sessions to start.
#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_member_session_needs_an_open_project() {
    use vis_gateway_core::store::{NewProject, NewSession, ProjectPatch, Store as _};
    let base = std::env::temp_dir().join(format!("vis-member-open-{}", std::process::id()));
    let people = base.join("people");
    std::fs::create_dir_all(people.join("bob")).unwrap();
    let base = std::fs::canonicalize(&base).unwrap();
    let (people, root) = (base.join("people"), base.join("people/bob"));
    let path = base.join("vis.mdb");
    let bob = vis_store_sqlite::ownership::session::provision(
        &vis_store_sqlite::SqliteStore::open(&path).unwrap(),
        "bob",
    )
    .unwrap();
    let (store, opened, worker) =
        crate::store::NativeStore::start(path.to_string_lossy().into_owned(), base.clone())
            .unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    member::reserve(&people).unwrap();
    member::bind(&root, &bob).unwrap();
    let project = store
        .project_create(NewProject {
            name: "Personal".into(),
            owner_id: Some(bob.clone()),
            root: Some(root.to_string_lossy().into_owned()),
            color: None,
        })
        .await
        .unwrap();
    let made = store
        .session_create(NewSession {
            owner: Some(bob),
            project_id: Some(project.id.clone()),
            ..Default::default()
        })
        .await
        .unwrap();
    let archive = |archived: bool| {
        let patch = ProjectPatch {
            archived: Some(archived),
            ..Default::default()
        };
        store.project_patch(project.id.clone(), patch)
    };
    // The programs of the gateway host run outside the jail.
    let files = crate::host::files::SessionFiles {
        store: Arc::new(store.clone()),
        configuration: Default::default(),
    };
    let sid = Some(made.facts.session.id.clone());
    let openers = vis_gateway_core::services::FileHost::files(
        &files,
        &vis_gateway_core::Request::new("GET", "/"),
        sid,
        vis_gateway_core::services::FileCall::Openers,
    )
    .await;
    assert_eq!(openers.unwrap_err().status, 403);
    drop(files);
    let mut seen = vec![
        check_open_project(&store, made.facts.binding())
            .await
            .is_ok(),
    ];
    archive(true).await.unwrap();
    seen.push(
        check_open_project(&store, made.facts.binding())
            .await
            .is_ok(),
    );
    archive(false).await.unwrap();
    seen.push(
        check_open_project(&store, made.facts.binding())
            .await
            .is_ok(),
    );
    let fresh = store
        .session_scope(made.facts.session.id.clone())
        .await
        .unwrap()
        .unwrap();
    seen.push(check_open_project(&store, fresh.binding()).await.is_ok());
    store.project_delete(project.id.clone()).await.unwrap();
    seen.push(check_open_project(&store, fresh.binding()).await.is_ok());
    assert_eq!(seen, [true, false, false, true, false]);
    drop(store);
    worker.join().unwrap();
    let _ = std::fs::remove_dir_all(&base);
}

#[cfg(unix)]
#[tokio::test]
#[ignore = "Needs the staged session package and jail resources"]
async fn sdk_dispatches_through_the_installed_session_catalog() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let scratch = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = scratch.0.join("state");
    let root = scratch.0.join("project");
    let runtime = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), &home);
    disable_compiler_workers(&home, &[]);
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("probe.txt"), "exact parity marker").unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = Arc::new(vis_gateway_core::Gateway::with_services(
        Default::default(),
        vis_gateway_core::Ports {
            clock: Arc::new(crate::server::NativeClock(Instant::now())),
            random: Arc::new(NativeRandom),
            spawner: Arc::new(crate::server::NativeSpawner),
        },
        vis_gateway_core::ports::Readiness::Ready,
        vis_gateway_core::services::Services {
            store: Arc::new(store.clone()),

            ..Default::default()
        },
    ));
    let id = runtime.descriptor().id.clone();
    let mut host = Installed {
        home,
        store: store.clone(),
        configuration: Default::default(),
        packages: vec![runtime],
        _runtime_store: None,
        resources: Some(path("VIS_GATEWAY_RESOURCES")),
        resources_error: None,
        active_prompts: Default::default(),
        setting_catalogs: Default::default(),
        shell_states: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        shell_news: Default::default(),
        resource_cache: Default::default(),
        gateway: Lock::new(Arc::downgrade(&gateway)),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    };
    if let Some(executable) = env::var_os("VIS_TEST_SESSION_INTERPRETER") {
        let path = PathBuf::from(executable).canonicalize().unwrap();
        host.configuration.files = Arc::new(crate::config::NativeConfigFiles::default());
        host.configuration.paths.home = host.home.to_string_lossy().into_owned();
        fs::write(
            host.home.join("config.yml"),
            format!(
                "runtime_settings:\n  {id}:\n    interpreter: {}\n",
                vis_codec::json::to_string(&path).unwrap()
            ),
        )
        .unwrap();
    }
    let host = Arc::new(host);
    let facts = store
        .session_create(NewSession {
            runtime_id: Some(id),
            root: Some(root.to_string_lossy().into_owned()),
            ..Default::default()
        })
        .await
        .unwrap()
        .facts;

    let tool = |name: &str, args: Vec<Value>| vis_contract::extensions::SessionToolRequest {
        name: name.to_owned(),
        args,
        kwargs: Default::default(),
    };
    let result = host
        .run_tool(
            facts.clone(),
            NativeRandom.uuid().unwrap(),
            tool("grep", vec!["parity marker".into()]),
        )
        .await
        .unwrap();
    assert!(result.to_string().contains("probe.txt"), "{result:?}");
    let result = host
        .run_tool(
            facts.clone(),
            NativeRandom.uuid().unwrap(),
            tool("show", vec!["probe.txt".into()]),
        )
        .await
        .unwrap();
    assert!(
        result.to_string().contains("exact parity marker"),
        "{result:?}"
    );
    let missing = host
        .run_tool(
            facts.clone(),
            NativeRandom.uuid().unwrap(),
            tool("show", vec!["does-not-exist.txt".into()]),
        )
        .await;
    assert_eq!(host.retained.idle(), 1);
    assert_eq!(missing.unwrap_err().kind(), "tool-failed");
    let refusal = host
        .run_tool(
            facts,
            NativeRandom.uuid().unwrap(),
            tool("missing.tool", vec![]),
        )
        .await
        .unwrap_err();
    assert_eq!(refusal.status, 403);
    drop(host);
    drop(gateway);
    drop(store);
    crate::server::stop_detached().await;
    worker.join().unwrap();
}
