use super::super::*;
use vis_guest::native::discover_installed;

/// A file name that no other test run uses.
fn mark(home: &Path) -> String {
    format!("vis-mark-{}", home.file_name().unwrap().to_str().unwrap())
}

fn snapshot(
    home: &Path,
    name: &str,
    runtime: &str,
    programs: BTreeMap<String, PathBuf>,
) -> Snapshot {
    let run = home.join(name);
    let frozen = run.join("snapshot");
    fs::create_dir_all(&frozen).unwrap();
    fs::write(
        frozen.join("proof.py"),
        r#"import os
import sys
from pathlib import Path

from blockether.vis.aio import context

async def crash():
    marker = Path(os.environ["TMPDIR"]) / "crashed"
    if not marker.exists():
        marker.touch()
        os._exit(42)

async def proof():
    return [
        vars(sys).setdefault("proof_process", os.urandom(8).hex()),
        os.environ["VIS_HOME"],
        os.environ["TMPDIR"],
        os.environ.get("VIS_EXTENSION_EXECUTABLES"),
        [os.environ.get("ALPHA_TOKEN"), await context.env("ALPHA_TOKEN")],
    ]

async def temp():
    own = Path(os.environ["TMPDIR"])
    (own / "MARK").write_text(own.name)
    seen = []
    for path in ["/tmp/MARK", "ROOT/alpha/MARK", "ROOT/beta/MARK"]:
        try:
            seen.append(Path(path).read_text())
        except OSError:
            seen.append(None)
    try:
        Path("/tmp/MARK").write_text(own.name)
        seen.append(True)
    except OSError:
        seen.append(False)
    return seen
"#
        .replace("MARK", &mark(home))
        .replace("ROOT", home.to_str().unwrap()),
    )
    .unwrap();
    Snapshot {
        id: crate::server::NativeRandom.uuid().unwrap(),
        scratch: Scratch(run),
        root: frozen.clone(),
        installed: frozen.join("vis-extension.json"),
        declaration: manifest::declared(
            json!({"contract_version":2, "name":name, "description":"Inspect this worker.",
            "implementations":{(runtime):"proof.py"},
            "permissions":{"env": if name == "alpha" { vec!["ALPHA_TOKEN"] } else { vec![] }},
            "tools":[
                {"id":"proof","doc":"Inspect this worker.","parameters":[],"result":{"type":"array"}},
                {"id":"temp","doc":"Try temp files.","parameters":[],"result":{"type":"array"}},
                {"id":"crash","doc":"Crash this worker once.","parameters":[],"result":{"type":"null"}}
            ]}),
        ),
        implementation: "proof.py".into(),
        native_entry: None,
        built_in: None,
        prepared: Object::new(),
        policy: Policy {
            enabled: true,
            // Different grants must not split the unconfined worker.
            read_only: programs.values().cloned().collect(),
            ..Default::default()
        },
        session_root: None,
        project: false,
        source_dir: None,
        loose_review: None,
        state_directory: Some(
            state_directory::Directory::for_package(
                home,
                runtime,
                PackageLayer::Global,
                home,
                name,
            )
            .unwrap(),
        ),
        vis_home: Some(home.to_owned()),
        programs,
        host_programs: BTreeMap::new(),
    }
}

async fn invoke(worker: &Extensions, tool: &str) -> Result<Value, vis_gateway_core::ApiError> {
    worker
        .call(
            tool,
            HostArguments {
                session: None,
                args: vec![],
                kwargs: None,
                tool_args: None,
                call_display: None,
            },
        )
        .await
}

async fn inspect(worker: &Extensions, tool: &str) -> Value {
    invoke(worker, tool).await.unwrap()
}

#[tokio::test]
#[ignore = "needs a staged native runtime and jail resources"]
async fn installed_packages_keep_their_own_state_in_shared_and_dedicated_workers() {
    let staged = env::var_os("VIS_UPSYNC_RUNTIME_HOME").expect("Set VIS_UPSYNC_RUNTIME_HOME.");
    let resources =
        PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").expect("Set VIS_GATEWAY_RESOURCES."));
    let shared: bool = env::var("VIS_TEST_RUNTIME_PACKAGES")
        .expect("Set VIS_TEST_RUNTIME_PACKAGES to the runtime's packages capability.")
        .parse()
        .unwrap();
    let package = discover_installed(Path::new(&staged))
        .unwrap()
        .into_iter()
        .find(|package| package.descriptor().id == vis_config::distribution_runtime())
        .unwrap();
    let runtime = Arc::new(crate::host::runtime::interpreter::bind(package, &Value::Null).unwrap());
    async {
        prove(runtime.clone(), &resources, false, shared).await;
        // Without user namespaces the Linux jail refuses the programs of an extension.
        if cfg!(not(target_os = "linux")) || vis_guest::jail::userns::proxy_available() {
            prove(runtime, &resources, true, false).await;
        }
        crate::server::stop_detached().await;
    }
    .await;
}

/// Production code: real extension workers in the real jail, not a model.
/// Keep it: evidence for private temp files (USER-23).
#[tokio::test]
#[ignore = "needs a staged native runtime and jail resources"]
async fn two_jailed_extensions_do_not_share_temp_files() {
    let staged = env::var_os("VIS_UPSYNC_RUNTIME_HOME").expect("Set VIS_UPSYNC_RUNTIME_HOME.");
    let resources =
        PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").expect("Set VIS_GATEWAY_RESOURCES."));
    let package = discover_installed(Path::new(&staged))
        .unwrap()
        .into_iter()
        .find(|package| package.descriptor().id == vis_config::distribution_runtime())
        .unwrap();
    let runtime = Arc::new(crate::host::runtime::interpreter::bind(package, &Value::Null).unwrap());
    // The run without a jail is the control: there the probe reaches every file.
    for jailed in [false, true] {
        try_temp(runtime.clone(), &resources, jailed).await;
    }
    crate::server::stop_detached().await;
}

async fn try_temp(runtime: Arc<Package>, resources: &Path, jailed: bool) {
    // As in production, Linux scratch is not in /tmp: the jail links /tmp to it.
    let base = if cfg!(target_os = "linux") {
        PathBuf::from("/var/tmp")
    } else {
        env::temp_dir().canonical().unwrap()
    };
    let home = Scratch(base.join(crate::server::NativeRandom.uuid().unwrap()));
    fs::create_dir(&home.0).unwrap();
    fs::write(
        home.0.join("config.yaml"),
        format!("jail:\n  enabled: {jailed}\n"),
    )
    .unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = fixture_gateway();
    let host = HostContext {
        store,
        session: "temp-proof".into(),
        attachments: Default::default(),
        gateway: Arc::downgrade(&gateway),
    };
    let id = runtime.descriptor().id.clone();
    let mut catalog = Extensions::default();
    let mut tools = BTreeMap::new();
    for name in ["alpha", "beta"] {
        let (worker, bound, declaration) = start_pooled(
            runtime.clone(),
            resources,
            home.0.clone(),
            snapshot(&home.0, name, &id, BTreeMap::new()),
            &host,
            StartOptions {
                specs: vec![],
                sources: SOURCES,
                nested: None,
                automation_input: None,
                activity: None,
                worker_settings: Default::default(),
            },
            None,
        )
        .await
        .unwrap();
        catalog.add(&mut tools, worker, bound, &declaration);
    }
    catalog.tools = Arc::new(tools);

    let shared = Path::new("/tmp").join(mark(&home.0));
    let mut seen = Vec::new();
    for tool in ["alpha/temp", "beta/temp", "alpha/temp"] {
        fs::write(&shared, "host").unwrap();
        let found = inspect(&catalog, tool).await;
        seen.push((found, fs::read_to_string(&shared).unwrap()));
    }
    fs::remove_file(&shared).unwrap();
    // Both files exist, so a missing one in a worker is a refusal.
    for name in ["alpha", "beta"] {
        let file = home.0.join(name).join(mark(&home.0));
        assert_eq!(fs::read_to_string(file).unwrap(), name);
    }
    eprintln!("extension temp files, jailed {jailed}: {seen:?}");
    if !jailed {
        assert_eq!(seen[1].0, json!(["host", "alpha", "beta", true]));
        assert_eq!(seen[1].1, "beta");
        return;
    }
    let private = cfg!(target_os = "linux") && vis_guest::jail::userns::proxy_available();
    let tmp = |name: &str| if private { json!(name) } else { Value::Null };
    assert_eq!(seen[1].0, json!([tmp("beta"), null, "beta", private]));
    assert_eq!(seen[2].0, json!([tmp("alpha"), "alpha", null, private]));
    assert!(seen.iter().all(|(_, host)| host == "host"), "{seen:?}");
}

/// A loose file of the project, as `gamma`.
async fn loose(home: &Path, runtime: &Arc<Package>, resources: &Path) -> Snapshot {
    let staged = PathBuf::from(env::var_os("VIS_UPSYNC_RUNTIME_HOME").unwrap());
    if !home.join("runtimes").exists() {
        std::os::unix::fs::symlink(staged.join("runtimes"), home.join("runtimes")).unwrap();
    }
    let root = home.join("work");
    let directory = root.join(".vis/extensions");
    fs::create_dir_all(&directory).unwrap();
    fs::write(
        directory.join("gamma.py"),
        r#"import os
import sys
from blockether.vis import Extension, context
ext = Extension("gamma", description="Inspect this worker.", prompt="Use proof.")

async def proof() -> list:
    """Inspect this worker."""
    assert context.is_detached() is False
    return [
        vars(sys).setdefault("proof_process", os.urandom(8).hex()),
        os.environ["VIS_HOME"],
        os.environ["TMPDIR"],
        os.environ.get("VIS_EXTENSION_EXECUTABLES"),
    ]

ext.expose(proof, name="proof")
"#,
    )
    .unwrap();
    // The worker that reads this file dies. Its last words must stay in a log.
    fs::write(
        directory.join("broken.py"),
        "import os\nos.write(2, b'no such device\\n')\nos._exit(3)\n",
    )
    .unwrap();
    let (_, user) = crate::host::runtime::host_roots(home).unwrap();
    let (mut rows, failed) = loose::pick(home, &user, Some(&root), SOURCES, runtime, resources)
        .await
        .unwrap();
    let logs = worker_logs(home);
    assert_eq!((rows.len(), failed.len()), (1, 1), "{failed:?} {logs:?}");
    assert_eq!(logs, ["no such device\n"]);
    rows.pop().unwrap()
}

fn worker_logs(home: &Path) -> Vec<String> {
    let days = fs::read_dir(crate::runtime_dir::logs(home)).unwrap();
    days.flat_map(|day| fs::read_dir(day.unwrap().path()).unwrap())
        .filter_map(|worker| fs::read_to_string(worker.unwrap().path().join("worker.log")).ok())
        .collect()
}

const SOURCES: ConfigSources = ConfigSources {
    global: true,
    project: true,
};

fn fixture_gateway() -> Arc<vis_gateway_core::Gateway> {
    use vis_gateway_core::{
        Config, Gateway, Ports,
        ports::Readiness,
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    Arc::new(Gateway::new(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
    ))
}

async fn prove(runtime: Arc<Package>, resources: &Path, jailed: bool, shared: bool) {
    let home = Scratch(
        env::temp_dir()
            .canonical()
            .unwrap()
            .join(crate::server::NativeRandom.uuid().unwrap()),
    );
    fs::create_dir(&home.0).unwrap();
    fs::write(
        home.0.join("config.yaml"),
        format!("jail:\n  enabled: {jailed}\nenvironment:\n  ALPHA_TOKEN:\n    literal: one\n"),
    )
    .unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = fixture_gateway();
    let host = HostContext {
        store,
        session: "mux-proof".into(),
        attachments: Default::default(),
        gateway: Arc::downgrade(&gateway),
    };
    let id = &runtime.descriptor().id;
    let tool = BTreeMap::from([("true".to_owned(), PathBuf::from("/usr/bin/true"))]);
    let snapshots = vec![
        snapshot(&home.0, "alpha", id, tool.clone()),
        snapshot(&home.0, "beta", id, BTreeMap::new()),
        loose(&home.0, &runtime, resources).await,
    ];
    let pool = Arc::new(pool::Pool::new(&snapshots, &host.session));
    let starts = snapshots
        .into_iter()
        .map(|snapshot| {
            start_pooled(
                runtime.clone(),
                resources,
                home.0.clone(),
                snapshot,
                &host,
                StartOptions {
                    specs: vec![],
                    sources: SOURCES,
                    nested: None,
                    automation_input: None,
                    activity: None,
                    worker_settings: Default::default(),
                },
                Some(pool.clone()),
            )
        })
        .collect();
    let mut catalog = Extensions::default();
    let mut tools = BTreeMap::new();
    for row in join_all(starts).await {
        let (worker, bound, declaration) = row.unwrap();
        catalog.add(&mut tools, worker, bound, &declaration);
    }
    catalog.tools = Arc::new(tools);
    let [alpha, beta, gamma] = proofs(&catalog).await;
    assert_eq!(alpha[0] == beta[0], shared, "{alpha}, {beta}");
    assert_eq!(catalog.live_workers(), 3);
    assert_eq!(catalog.live_processes(), if shared { 1 } else { 3 });
    // A loose file joins the same process when the jail is off.
    assert_eq!(alpha[0] == gamma[0], shared, "{alpha}, {gamma}");
    // The loose lane keeps its own scratch and an empty set of reviewed programs.
    assert_eq!(gamma[1], gamma[2], "{gamma}");
    assert_ne!(gamma[2], alpha[2], "{gamma}");
    assert_eq!(gamma[3], json!("{}"), "{gamma}");
    for (name, value) in [("alpha", &alpha), ("beta", &beta)] {
        assert!(Path::new(value[1].as_str().unwrap()).ends_with(name));
        assert_eq!(Path::new(value[2].as_str().unwrap()), home.0.join(name));
    }
    assert_eq!(alpha[3], json!(json!(tool).to_string()), "{alpha}");
    assert_eq!(beta[3], Value::Null, "{beta}");
    // Only the package that declares a variable gets it, in its process and through the SDK.
    assert_eq!(alpha[4], json!(["one", "one"]), "{alpha}");
    assert_eq!(beta[4], json!([null, null]), "{beta}");
    if shared {
        recover(&catalog, [&alpha, &beta, &gamma]).await;
    }
    let beta = inspect(&catalog, "beta/proof").await;
    catalog.workers[0].peer.abort();
    assert_eq!(inspect(&catalog, "beta/proof").await, beta);
}

/// Each proof starts with the mark of its process. A PID does not tell two processes
/// apart: on Linux each jail counts its own PIDs.
async fn proofs(catalog: &Extensions) -> [Value; 3] {
    let (alpha, beta, gamma) = tokio::join!(
        inspect(catalog, "alpha/proof"),
        inspect(catalog, "beta/proof"),
        inspect(catalog, "proof"),
    );
    [alpha, beta, gamma]
}

async fn recover(catalog: &Extensions, prior: [&Value; 3]) {
    // The marker makes an accidental replay succeed. The interrupted call must fail.
    let interrupted = invoke(catalog, "alpha/crash").await.unwrap_err();
    assert_eq!(
        interrupted.envelope()["error"]["message"],
        "The runtime worker stopped."
    );
    assert!(
        Path::new(prior[0][2].as_str().unwrap())
            .join("crashed")
            .exists()
    );
    let [alpha, beta, gamma] = proofs(catalog).await;
    assert_ne!(alpha[0], prior[0][0]);
    assert_eq!(alpha[0], beta[0]);
    assert_eq!(alpha[0], gamma[0]);
    assert!(catalog.workers.iter().all(|worker| worker.peer.is_active()));
    assert_eq!(catalog.live_processes(), 1);
    for (next, old) in [alpha, beta, gamma].iter().zip(prior) {
        assert_eq!(next.as_array().unwrap()[1..], old.as_array().unwrap()[1..]);
    }
}
