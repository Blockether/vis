//! Reload the extensions at each awkward moment of a running turn.
//!
//! Run `tools/test-env stage` first. `tools/test-env stage --paths` prints the package stage and
//! the jail resources. Set `VIS_TEST_SESSION_PACKAGE` to the staged runtime package directory and
//! `VIS_GATEWAY_RESOURCES` to the jail resources. Then run
//! `cargo test -p vis-gateway-server --lib reload_stress -- --ignored --test-threads=1`.

use super::*;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;

/// The durable state gets one row for each hook call, so a skipped call is visible.
const PROBE: &str = r#"import time
from blockether import vis
from blockether.vis import hooks, state
ext = vis.Extension("NAME", description="Log each hook call.", prompt="Use NAME_who to check the version.")
def log(when, event):
    last = event["args"][0].strip().splitlines()[-1]
    state.set(f"{time.time_ns():020d} {when}", f"NAME VERSION {when} {last}")
@ext.hook(when="before", op="py3")
def before(event):
    log("before", event)
    if "refuse-me" in event["args"][0]:
        return hooks.block("refused by VERSION")
@ext.hook(when="after", op="py3")
def after(event):
    log("after", event)
async def NAME_who() -> str:
    """Give the version."""
    return "NAME VERSION"
ext.expose(NAME_who, name="NAME_who")
async def NAME_pin(text: str) -> str:
    """Attach a file and read it back."""
    row = vis.Attachment.publish(text.encode(), filename="NAME.txt")
    return vis.Attachment.get(row.id).read().decode()
ext.expose(NAME_pin, name="NAME_pin")
"#;

struct Active;
impl vis_gateway_core::turns::Turns for Active {
    fn active_activation(&self, _: &str, activation: &str) -> bool {
        activation == "turn"
    }
}

struct Rig {
    turn: Arc<LazyWorker>,
    host: Arc<Installed>,
    facts: SessionFacts,
    tool: String,
    run: Arc<vis_engine::driver::Run>,
    root: PathBuf,
    _gateway: Arc<vis_gateway_core::Gateway>,
    _scratch: Scratch,
}

impl Rig {
    async fn new() -> Self {
        Self::with_disabled(&[]).await
    }

    async fn with_disabled(extra: &[&str]) -> Self {
        let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
        let scratch = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
        let home = scratch.0.join("state");
        let root = scratch.0.join("project");
        disable_compiler_workers(&home, extra);
        let runtime = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), &home);
        fs::create_dir_all(root.join(".vis/extensions")).unwrap();
        let root = root.canonicalize().unwrap();
        write_probe(&root, "guard", "v0");
        let (store, opened, _) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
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
            shell_ends: Default::default(),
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
        let (turn_id, run_id) = store.turn_for_proof(facts.session.id.clone()).await;
        Self {
            run: vis_engine::driver::Run {
                session_id: facts.session.id.clone(),
                turn_id,
                run_id,
            }
            .into(),
            turn,
            host,
            facts,
            tool: definition.name,
            root,
            _gateway: gateway,
            _scratch: scratch,
        }
    }

    fn call(&self, source: &str) -> Invocation {
        Invocation {
            run: self.run.clone(),
            iteration: 1,
            index: 0,
            call: vis_llm_providers::canonical::ToolCall {
                id: NativeRandom.uuid().unwrap(),
                name: self.tool.clone(),
                input: Value::Null,
            },
            source: source.into(),
            provider: None,
        }
    }

    async fn block(&self, source: &str) -> String {
        text(self.raw(source).await)
    }

    async fn raw(&self, source: &str) -> ToolResult {
        self.turn.evaluate(self.call(source), None).await
    }

    fn probe(&self, name: &str, version: &str) {
        write_probe(&self.root, name, version);
    }

    fn file(&self, name: &str) -> PathBuf {
        self.root.join(format!(".vis/extensions/{name}.py"))
    }

    async fn reload(&self) {
        self.host.reload_extensions(None, true).await.unwrap();
    }

    async fn reload_session(&self) -> vis_gateway_core::extensions::Reload {
        let id = self.facts.session.id.clone();
        self.host.reload_session(id).await.unwrap()
    }

    /// Each hook call in order.
    async fn lines(&self) -> Vec<String> {
        let store = self.host.store.clone();
        tokio::task::spawn_blocking(move || {
            let mut rows = BTreeMap::new();
            for name in ["guard", "other"] {
                let state = store
                    .extension_state(name.into(), vis_gateway_core::turns::State::List)
                    .unwrap();
                for (at, line) in state.as_object().unwrap() {
                    rows.insert(format!("{at} {name}"), line.as_str().unwrap().to_owned());
                }
            }
            rows.into_values().collect()
        })
        .await
        .unwrap()
    }

    async fn count(&self, line: &str) -> usize {
        self.lines().await.iter().filter(|row| *row == line).count()
    }

    fn scope_closed(&self) -> bool {
        let scope = self.turn.scope.lock();
        scope.catalog.as_ref().is_some_and(|row| row.is_closed())
    }
}

fn write_probe(root: &Path, name: &str, version: &str) {
    let text = PROBE.replace("NAME", name).replace("VERSION", version);
    fs::write(root.join(format!(".vis/extensions/{name}.py")), text).unwrap();
}

fn text(result: ToolResult) -> String {
    format!(
        "{}{}",
        result.stdout.unwrap_or_default(),
        result.error.unwrap_or_default()
    )
}

async fn until(what: &str, mut ready: impl FnMut() -> bool) {
    let wait = async {
        while !ready() {
            tokio::time::sleep(Duration::from_millis(2)).await;
        }
    };
    tokio::time::timeout(Duration::from_secs(60), wait)
        .await
        .unwrap_or_else(|_| panic!("timed out: {what}"));
}

async fn run(test: impl Future<Output = ()>) {
    let limit = Duration::from_secs(400);
    Box::pin(async {
        tokio::time::timeout(limit, test).await.expect("deadlock");
    })
    .await;
}

#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn shell_access_tracks_setting_changes_in_a_running_turn() {
    use vis_gateway_core::store::SettingOwner;
    run(Box::pin(async {
        let rig = Rig::new().await;
        let probe = "print('bash' in globals())";
        assert_eq!(rig.block(probe).await.trim(), "True");
        let store = &rig.host.store;
        let owner = SettingOwner::Session(rig.facts.session.id.clone());
        for (value, expected) in [(Some(json!(false)), "False"), (None, "True")] {
            let current = store.settings_read(owner.clone()).await.unwrap();
            store
                .settings_write(
                    owner.clone(),
                    current,
                    BTreeMap::from([("bash".into(), value)]),
                )
                .await
                .unwrap();
            assert_eq!(rig.block(probe).await.trim(), expected);
        }
    }))
    .await;
}

/// One reload after the renewal and before the `before` hooks.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn reload_between_the_renewal_and_the_before_hook() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        assert!(
            rig.block("print('refuse-me') # warm")
                .await
                .contains("refused by v0")
        );
        rig.reload().await;
        assert!(rig.scope_closed());
        let (out, ()) = tokio::join!(rig.block("print('refuse-me') # mark-b1"), async {
            until("renewal", || !rig.scope_closed()).await;
            // The block now starts its session worker.
            rig.reload().await;
        });
        assert!(
            out.contains("refused by v0"),
            "the guard was skipped: {out}"
        );
    }))
    .await;
}

/// An `after` hook that gives time for a reload or a stop.
fn slow_after(rig: &Rig, version: &str) {
    let text = PROBE.replace("NAME", "guard").replace("VERSION", version);
    let text = text.replace(
        "    log(\"after\", event)",
        "    log(\"started\", event)\n    time.sleep(0.6)\n    log(\"after\", event)",
    );
    fs::write(rig.file("guard"), text).unwrap();
}

/// A reload while the `after` hook runs lets it finish. It runs once, on the old code.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn reload_while_the_after_hook_runs() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        slow_after(&rig, "v1");
        rig.reload().await;
        let source = "print('ran') # mark-b3";
        let (out, ()) = tokio::join!(rig.block(source), async {
            while rig.count(&format!("guard v1 started {source}")).await == 0 {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
            slow_after(&rig, "v2");
            rig.reload().await;
        });
        assert_eq!(out.trim(), "ran");
        let rows = rig.lines().await;
        let calls: Vec<_> = rows.iter().filter(|row| row.ends_with(source)).collect();
        let wanted = ["before", "started", "after"].map(|when| format!("guard v1 {when} {source}"));
        assert_eq!(calls, wanted.iter().collect::<Vec<_>>());
        rig.block("print('next')").await;
        assert_eq!(rig.count("guard v2 after print('next')").await, 1);
    }))
    .await;
}

/// `/reload` in a session registers its new automations and drops the removed ones.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_session_reload_refreshes_the_automations() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        let known = || {
            let rows = rig.host.automation_runtimes.lock();
            rows.get("").map_or(0, |rows| rows.len())
        };
        rig.reload_session().await;
        assert_eq!(known(), 0);
        rig.install(
            &json!({"automations":[{"key":"tick", "name":"Tick", "handler":"tick",
            "triggers":[{"kind":"every", "seconds":3600}]}]}),
        )
        .await;
        rig.reload_session().await;
        assert_eq!(known(), 1);
        fs::remove_dir_all(rig.host.home.join("extensions/.runtimes/python/sealed")).unwrap();
        rig.reload_session().await;
        assert_eq!(known(), 0);
    }))
    .await;
}

#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_loose_project_automation_runs_only_in_its_scope() {
    use crate::host::extensions::{AutomationCall, InstalledContext, run_automation};
    use vis_contract::{automations::AutomationOwner, worker::CallId};

    run(Box::pin(async {
        let rig = Rig::new().await;
        fs::remove_file(rig.root.join(".vis/extensions/guard.py")).unwrap();
        let file = rig.root.join(".vis/extensions/clock.py");
        fs::write(
            &file,
            r#"from blockether import vis
ext = vis.Extension("clock", description="Run on time.", permissions={
    "files": [{"path": "${root}/target", "mode": "read", "reason": "Measure build output."}]
})
@ext.automation(key="tick", triggers=[{"kind":"every", "seconds":1800}], session="temporary")
def tick(event):
    """Do one tick."""
    return "ticked"
"#,
        )
        .unwrap();
        let report = rig.reload_session().await;
        assert!(
            rig.host
                .automation_runtimes
                .lock()
                .get(rig.root.to_str().unwrap())
                .is_some_and(|rows| rows.contains_key(&("clock".into(), "tick".into()))),
            "{:?}",
            report.scopes
        );
        let host = InstalledContext {
            store: rig.host.store.clone(),
            session: rig.facts.session.id.clone(),
            attachments: Default::default(),
            gateway: rig.host.gateway.lock().clone(),
        };
        let invoke = |project, change| {
            let path = file.clone();
            run_automation(
                rig.host.home.clone(),
                rig.host.resources.as_deref().unwrap(),
                rig.host.package(&rig.facts.session.runtime_id).unwrap(),
                &host,
                AutomationCall {
                    owner: AutomationOwner {
                        extension: "clock".into(),
                        key: "tick".into(),
                        root: rig.root.to_string_lossy().into_owned(),
                    },
                    root: Some(rig.root.clone()),
                    sources: ConfigSources {
                        global: false,
                        project,
                    },
                    id: CallId(NativeRandom.uuid().unwrap()),
                    payload: Default::default(),
                    timeout_ms: 10000,
                    watch: Box::new(move |_| {
                        if change {
                            let source = fs::read_to_string(&path).unwrap();
                            fs::write(&path, source.replace("ticked", "changed")).unwrap();
                        }
                    }),
                },
            )
        };
        assert!(invoke(false, false).await.is_err());
        let error = invoke(true, false).await.unwrap_err();
        assert!(error.contains("could not start"), "{error}");
        fs::create_dir(rig.root.join("target")).unwrap();
        assert_eq!(invoke(true, false).await.unwrap(), json!("ticked"));
        assert!(invoke(true, true).await.is_err());
        fs::remove_file(&file).unwrap();
        assert!(invoke(true, false).await.is_err());
    }))
    .await;
}

/// The worker checks no trigger itself: its interpreter has no `jsonschema`.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_loose_file_registers_its_automation() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        let file = rig.host.home.join("extensions/clock.py");
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        let text = |trigger: &str| {
            format!("from blockether import vis\next = vis.Extension(\"clock\", description=\"Run on time.\")\n@ext.automation(key=\"tick\", triggers=[{trigger}])\ndef tick(event):\n    \"\"\"Do one tick.\"\"\"\n")
        };
        let known = || {
            let rows = rig.host.automation_runtimes.lock();
            rows.get("").map_or(0, |rows| rows.len())
        };
        for trigger in [
            "{'kind': 'every', 'seconds': 3600}",
            "{'kind': 'cron', 'expression': '0 9 * * 1', 'timezone': 'Europe/Warsaw'}",
        ] {
            fs::write(&file, text(trigger)).unwrap();
            let report = rig.reload_session().await;
            assert_eq!((report.failed, known()), (0, 1), "{:?}", report.scopes);
        }
        fs::write(&file, text("{'kind': 'every', 'seconds': 5}")).unwrap();
        rig.reload_session().await;
        rig.block("print('next')").await;
        let failure = {
            let scope = rig.turn.scope.lock();
            let rows = &scope.catalog.as_ref().unwrap().failed;
            rows.iter().map(|row| row.error.clone()).collect::<String>()
        };
        assert!(failure.contains("Entry 1 of"), "{failure}");
    }))
    .await;
}

/// The block is settled; a stop during its `after` hook keeps its result.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_stop_after_the_block_keeps_its_result() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        slow_after(&rig, "v1");
        rig.reload().await;
        let source = "print('ended') # mark-e";
        let cancel = Cancel::default();
        let (out, ()) = tokio::join!(rig.turn.run_cancellable(rig.call(source), &cancel), async {
            while rig.count(&format!("guard v1 started {source}")).await == 0 {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
            cancel.stop();
        });
        let out = out.map(text);
        assert!(
            out.is_some_and(|out| out.contains("ended")),
            "the settled result was dropped"
        );
    }))
    .await;
}

/// The model must know what a block did before a stop cut it.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_stop_in_a_block_keeps_its_output_so_far() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        let started = rig.root.join("started");
        let source = format!(
            "import time\nprint('half done', flush=True)\nopen({started:?}, 'w').close()\ntime.sleep(30)"
        );
        let cancel = Cancel::default();
        let (out, ()) = tokio::join!(
            rig.turn.run_cancellable(rig.call(&source), &cancel),
            async {
                while !started.exists() {
                    tokio::time::sleep(Duration::from_millis(10)).await;
                }
                cancel.stop();
            }
        );
        let out = out.unwrap();
        assert_eq!(
            out.unfinished,
            Some(vis_contract::calls::Unfinished::Interrupted)
        );
        assert_eq!(
            out.stdout.as_deref().map(str::trim),
            Some("half done\n\n[Output incomplete.]")
        );
        assert_eq!(out.error, None);
    }))
    .await;
}

/// The extension directory cannot be read when the turn renews its scope.
#[tokio::test]
#[cfg(unix)]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn an_unreadable_directory_does_not_drop_the_guard() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        assert!(
            rig.block("print('refuse-me') # h0")
                .await
                .contains("refused by v0")
        );
        rig.reload().await;
        let dir = rig.root.join(".vis/extensions");
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o000)).unwrap();
        let out = rig.raw("print('refuse-me') # h1").await;
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o755)).unwrap();
        rig.reload().await;
        let next = rig.block("print('refuse-me') # h2").await;
        assert!(next.contains("refused by v0"), "{next}");
        assert!(text(out).contains("did not run"), "the guard was dropped");
    }))
    .await;
}

/// An `after` hook still holds the old extensions when the load of the next block fails.
#[tokio::test]
#[cfg(unix)]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_failed_load_does_not_run_old_tools() {
    run(Box::pin(async {
        // A before hook refuses the whole block instead of stopping stale tools.
        let rig = Rig::with_disabled(&["vis-lang-python"]).await;
        let text = "from blockether import vis\next = vis.Extension(\"guard\", description=\"Give a version.\", prompt=\"Use old_tool to check the version.\")\nasync def old_tool() -> str:\n    \"\"\"Give the version.\"\"\"\n    return \"old code\"\next.expose(old_tool, name=\"old_tool\")\n";
        fs::write(rig.file("guard"), text).unwrap();
        rig.reload().await;
        let call = "print(await old_tool())";
        assert_eq!(rig.block(call).await.trim(), "old code");
        let old = rig.turn.extensions();
        assert!(!old.guards(&rig.tool));
        let _hook = old.hold();
        rig.reload().await;
        let dir = rig.root.join(".vis/extensions");
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o000)).unwrap();
        let out = self::text(rig.raw(call).await);
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o755)).unwrap();
        assert!(!out.contains("old code"), "{out}");
        assert!(old.is_revoked(), "{out}");
    }))
    .await;
}

/// Each block is refused while the extensions of the project cannot be read.
#[tokio::test]
#[cfg(unix)]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_failed_load_refuses_the_block() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        assert!(
            rig.block("print('refuse-me') # h0")
                .await
                .contains("refused by v0")
        );
        rig.reload().await;
        let dir = rig.root.join(".vis/extensions");
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o000)).unwrap();
        let mut refused = Vec::new();
        for n in 0..2 {
            refused.push(rig.block(&format!("print('ran') # bad{n}")).await);
        }
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o755)).unwrap();
        for out in refused {
            assert!(out.contains("did not run"), "{out}");
        }
        rig.reload().await;
        let next = rig.block("print('refuse-me') # h2").await;
        assert!(next.contains("refused by v0"), "{next}");
        assert_eq!(rig.block("print('ran')").await.trim(), "ran");
    }))
    .await;
}

/// A shell, a task handle and a live value stay through a reload.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_background_shell_survives_reloads() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        let out = rig
            .block("gen = (n for n in range(9))\nsh = await bash('echo first; while [ ! -f stop ]; do echo tick; sleep 0.2; done; echo last', wait=0)\nprint((await bash.list())[0])")
            .await;
        let id = out.trim().to_owned();
        for n in 0..4 {
            rig.probe("guard", &format!("i{n}"));
            if n % 2 == 0 {
                rig.reload().await;
            } else {
                rig.reload_session().await;
            }
            let out = rig
                .block(&format!("again = await bash.get({id:?})\nrow = await again.snapshot()\nprint(next(gen), row['status'], 'first' in sh.stdout, id(sh) != 0, await bash.list(status='running'), await guard_who())"))
                .await;
            assert!(out.contains(&format!("{n} running True")), "{out}");
            assert!(out.contains(&format!("guard i{n}")), "{out}");
        }
        fs::write(rig.root.join("stop"), "").unwrap();
        let out = rig.block("await sh.wait()\nprint(sh.returncode, sh.stdout.split()[-1])").await;
        assert_eq!(out.trim(), "0 last");
        // A shell that starts after a reload is bound to the same session.
        let out = rig.block("two = await bash('echo new')\nprint(two.stdout.strip())").await;
        assert_eq!(out.trim(), "new");
    }))
    .await;
}

/// The worker and the new extension attach files after a reload.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn attachments_work_after_a_reload() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        let source = |n: usize| {
            format!("import base64\nrow = await attach({{'base64': base64.b64encode(b'own {n}').decode()}}, {{'filename':'own{n}.txt', 'kind':'doc', 'media_type':'text/plain'}})\nprint(base64.b64decode(b64) if isinstance(b64 := await read_attachment('own{n}.txt'), str) else b64)\nprint(await guard_pin('ext {n}'))\nprint(sorted(r['filename'] for r in await list_attachments()))")
        };
        for n in 0..3 {
            if n == 1 {
                rig.reload().await;
            } else if n == 2 {
                rig.reload_session().await;
            }
            let out = rig.raw(&source(n)).await;
            assert!(out.error.is_none(), "{:?}", out.error);
            let out = out.stdout.unwrap();
            assert!(out.contains(&format!("own {n}")), "{out}");
            assert!(out.contains(&format!("ext {n}")), "{out}");
        }
    }))
    .await;
}

/// An installed package whose approval was removed does not come back.
#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn a_revoked_package_never_comes_back() {
    run(Box::pin(async {
        let rig = Rig::new().await;
        rig.install(
            &json!({"hooks":[{"id":"hook_0", "phase":"before", "handler":"stop", "ops":["py3"]}]}),
        )
        .await;
        rig.reload().await;
        let on = rig.block("print('seal-me')").await;
        assert!(on.contains("sealed refusal"), "{on}");
        // A package with its approval ends its block. One without it stops at once.
        let held = rig.turn.extensions();
        let hold = held.hold();
        rig.reload().await;
        assert!(held.is_retired() && !held.is_revoked());
        rig.revoke_approvals();
        rig.reload().await;
        assert!(held.is_held() && held.is_revoked());
        drop(hold);
        for n in 0..5 {
            if n % 2 == 0 {
                rig.reload().await;
            } else {
                rig.reload_session().await;
            }
            let off = rig.raw("print('seal-me')").await;
            assert!(!text(off).contains("sealed refusal"));
            let rows = rig
                .turn
                .scope
                .lock()
                .catalog
                .as_ref()
                .unwrap()
                .declarations
                .clone();
            assert!(rows.iter().all(|row| row.name != "sealed"), "{rows:?}");
        }
    }))
    .await;
}

impl Rig {
    /// Install and approve the package `sealed` with these declarations.
    async fn install(&self, extra: &Value) {
        let project = self._scratch.0.join("package");
        fs::create_dir_all(&project).unwrap();
        let mut manifest = json!({"contract_version":2, "name":"sealed", "version":"1.0.0",
            "description":"Refuse a block.", "category":"tools",
            "implementations":{"python":"extension.py"}, "tools":[]});
        let rows = extra.as_object().unwrap().clone();
        manifest.as_object_mut().unwrap().extend(rows);
        fs::write(project.join("vis-extension.json"), manifest.to_string()).unwrap();
        fs::write(project.join("extension.py"), SEALED).unwrap();
        let home = self.host.home.canonicalize().unwrap();
        let runtime = self.host.packages[0].root().to_path_buf();
        let resources = self.host.resources.clone().unwrap();
        let user = self._scratch.0.canonicalize().unwrap();
        let src = project.canonicalize().unwrap();
        tokio::task::spawn_blocking(move || {
            crate::host::extensions::package::install_for_proof(
                &home, &user, &resources, &runtime, &src,
            );
        })
        .await
        .unwrap();
    }

    fn revoke_approvals(&self) {
        let mut removed = 0;
        for entry in fs::read_dir(self.host.home.join("extension-approvals")).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_some_and(|ext| ext == "json") {
                fs::remove_file(path).unwrap();
                removed += 1;
            }
        }
        assert!(removed > 0);
    }
}

const SEALED: &str = r#"from blockether.vis import Extension, hooks
ext = Extension()
@ext.hook(when="before", op="py3")
def stop(event):
    if "seal-me" in event["args"][0]:
        return hooks.block("sealed refusal")
"#;
