use super::super::*;
use vis_guest::native::discover_installed;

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
async def proof():
    return [
        os.getpid(),
        os.environ["VIS_HOME"],
        os.environ["TMPDIR"],
        os.environ.get("VIS_EXTENSION_EXECUTABLES"),
    ]
"#,
    )
    .unwrap();
    Snapshot {
        id: crate::server::NativeRandom.uuid().unwrap(),
        scratch: Scratch(run),
        root: frozen.clone(),
        installed: frozen.join("vis-extension.json"),
        declaration: json!({"contract_version":2, "name":name, "description":"Inspect this worker.",
            "implementations":{(runtime):"proof.py"},
            "tools":[{"id":"proof","doc":"Inspect this worker.","parameters":[],"result":{"type":"array"}}]}),
        implementation: "proof.py".into(),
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
            state_directory::Directory::for_package(home, runtime, "global", home, name).unwrap(),
        ),
        vis_home: Some(home.to_owned()),
        programs,
    }
}

async fn inspect(worker: &Extensions, tool: &str) -> Value {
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
        .unwrap()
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
    let runtime = Arc::new(
        discover_installed(Path::new(&staged))
            .unwrap()
            .into_iter()
            .find(|package| package.descriptor().id == vis_config::distribution_runtime())
            .unwrap(),
    );
    prove(runtime.clone(), &resources, false, shared).await;
    prove(runtime, &resources, true, false).await;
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
from blockether.vis import Extension
ext = Extension("gamma", description="Inspect this worker.")

async def proof() -> list:
    """Inspect this worker."""
    return [
        os.getpid(),
        os.environ["VIS_HOME"],
        os.environ["TMPDIR"],
        os.environ.get("VIS_EXTENSION_EXECUTABLES"),
    ]

ext.expose(proof, name="proof")
"#,
    )
    .unwrap();
    let (_, user) = crate::host::runtime::host_roots(home).unwrap();
    let (mut rows, failed) = loose::pick(home, &user, Some(&root), SOURCES, runtime, resources)
        .await
        .unwrap();
    assert_eq!((rows.len(), failed.len()), (1, 0), "{failed:?}");
    rows.pop().unwrap()
}

const SOURCES: ConfigSources = ConfigSources {
    global: true,
    project: true,
};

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
        format!("jail:\n  enabled: {jailed}\n"),
    )
    .unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = HostContext {
        store,
        session: "mux-proof".into(),
        attachments: Default::default(),
        gateway: Default::default(),
    };
    let id = &runtime.descriptor().id;
    let tool = BTreeMap::from([("true".to_owned(), PathBuf::from("/usr/bin/true"))]);
    let snapshots = vec![
        snapshot(&home.0, "alpha", id, tool.clone()),
        snapshot(&home.0, "beta", id, BTreeMap::new()),
        loose(&home.0, &runtime, resources).await,
    ];
    let pool = Rc::new(pool::Pool::new(&snapshots));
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
    let mut workers = join_all(starts).await.into_iter().map(|row| {
        let (worker, bound, declaration) = row.unwrap();
        Extensions::with_worker(worker, bound, &declaration)
    });
    let first = workers.next().unwrap();
    let second = workers.next().unwrap();
    let third = workers.next().unwrap();
    let (alpha, beta, gamma) = tokio::join!(
        inspect(&first, "alpha/proof"),
        inspect(&second, "beta/proof"),
        inspect(&third, "proof")
    );
    assert_eq!(alpha[0] == beta[0], shared, "{alpha}, {beta}");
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
    drop(first);
    assert_eq!(inspect(&second, "beta/proof").await, beta);
}
