use super::*;
use crate::host::extensions::package::Change;
use std::process::Command;

fn path(name: &str) -> PathBuf {
    PathBuf::from(env::var_os(name).unwrap_or_else(|| panic!("Set {name}.")))
}

fn workspace() -> Scratch {
    let (_, root) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    Scratch(root)
}

/// Turn off the built-in packages in the global store of `home`.
fn disable_built_ins(home: &Path, target: Target) {
    for name in [
        "vis-lang-clojure",
        "vis-lang-javascript",
        "vis-lang-python",
        "vis-lang-rust",
    ] {
        let container = native::base(&home.join("extensions"), target).join(name);
        fs::create_dir_all(&container).unwrap();
        fs::write(container.join(".disabled"), "").unwrap();
    }
}

fn install(home: &Path) -> PathBuf {
    let target = Target::host().unwrap();
    let stage = workspace();
    let bin = stage.0.join("bin");
    fs::create_dir(&bin).unwrap();
    let worker = bin.join("greet");
    fs::copy(path("VIS_TEST_NATIVE_GREET"), &worker).unwrap();
    assert!(
        Command::new(worker)
            .arg("manifest")
            .current_dir(&stage.0)
            .status()
            .unwrap()
            .success()
    );
    let archive = stage.0.join("greet.tar.gz");
    assert!(
        Command::new("tar")
            .args(["--format", "ustar", "-czf"])
            .arg(&archive)
            .args(["vis-extension.json", "bin/greet"])
            .current_dir(&stage.0)
            .env("COPYFILE_DISABLE", "1")
            .status()
            .unwrap()
            .success()
    );
    let bytes = fs::read(&archive).unwrap();
    let sha256 = vis_codec::etag::sha256_hex(&bytes);
    let manifest = stage.0.join("vis-extension-release.json");
    fs::write(&manifest, json!({"id":"greet", "version":"1.0.0", "protocol":{"min":1,"max":1},
        "packages":[{"target":target.wire(), "url":"greet.tar.gz", "format":"tar.gz", "sha256":sha256, "size":bytes.len()}]}).to_string()).unwrap();
    let output = Command::new(path("VIS_TEST_NATIVE_AGENT"))
        .env("HOME", home)
        .env("VIS_HOME", home)
        .env_remove("VIS_EXTENSIONS_DIR")
        .env("VIS_LOGIN_ENV", "0")
        .current_dir(home)
        .args(["extension", "install"])
        .arg(manifest)
        .args(["--sha256", &sha256])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    native::base(&home.join("extensions"), target).join("greet/1.0.0")
}

fn session_only(target: Target, home: &Path) -> Package {
    let descriptor: Value = serde_json::from_str(include_str!(
        "../../../../../../../../../contract/fixtures/runtime-package.json"
    ))
    .unwrap();
    let mut descriptor = descriptor["valid"]["Session role only"]["value"].clone();
    descriptor["descriptor_version"] = json!(3);
    descriptor
        .as_object_mut()
        .unwrap()
        .remove("protocol_version");
    descriptor["protocols"] = json!({"session":2});
    descriptor["session"]["state"] = json!({"format_id":"fixture","format_version":1});
    let dir = home.join("toy");
    fs::create_dir_all(dir.join("bin")).unwrap();
    fs::write(dir.join("vis-runtime.json"), descriptor.to_string()).unwrap();
    let command = dir.join("bin/toy");
    vis_testkit::write_program(&command, b"#!/bin/sh\nexit 99\n").unwrap();
    Package::read_at(&dir, target).unwrap()
}

async fn load(
    home: &Path,
    resources: &Path,
    runtime: Arc<Package>,
    store: NativeStore,
) -> Extensions {
    let (extensions, rows, failed) = Extensions::load_report(
        home.to_owned(),
        None,
        resources,
        ConfigSources {
            global: true,
            project: false,
        },
        runtime,
        HostContext {
            store,
            session: "native-package-proof".into(),
            attachments: Default::default(),
            gateway: Default::default(),
        },
    )
    .await
    .unwrap();
    assert!(failed.is_empty(), "{failed:?}");
    assert_eq!(rows.len(), 1);
    assert_eq!(extensions.workers.len(), 1);
    assert!(extensions.contains("greet/greet"));
    extensions
}

async fn greet(extensions: &Extensions) {
    let got = extensions
        .call(
            "greet/greet",
            Object::from_iter([("name".into(), json!("Vis"))]).into(),
        )
        .await
        .unwrap();
    assert_eq!(got, "Hello, Vis!");
}

async fn cancel(extensions: &Extensions) {
    let peer = &extensions.workers[0].peer;
    let reply = peer.call(Call {
        package: None,
        call: CallId("native-proof-cancel".into()),
        target: "greet".into(),
        kind: CallKind::Tool,
        arguments: Object::from_iter([
            ("name".into(), json!("Vis")),
            ("wait_for_cancel".into(), json!(true)),
        ]),
        context: CallContext::default(),
    });
    let stop = async {
        tokio::time::sleep(Duration::from_millis(100)).await;
        // Dropping an admitted tool cancels it and shuts down its worker.
    };
    tokio::select! {
        result = reply => panic!("The call should wait for cancellation, got {result:?}"),
        () = stop => (),
    }
    assert!(!peer.is_active());
}

fn review_tree(source: &Path, version: &str, target: Target) -> native::Review {
    let mut declaration: Value = serde_json::from_str(include_str!(
        "../../../../../../../../../contract/fixtures/extension-native.json"
    ))
    .unwrap();
    declaration["version"] = json!(version);
    declaration["permissions"]["executables"] =
        json!({"true": {"reason":"Verify a host executable pin.", "jail": false}});
    fs::create_dir_all(source.join("bin")).unwrap();
    fs::write(source.join("vis-extension.json"), declaration.to_string()).unwrap();
    let worker = source.join("bin/greet");
    vis_testkit::write_program(&worker, b"not runnable as a program").unwrap();
    native::inspect(
        source,
        native::ArchiveReview {
            source: "fixture".into(),
            release: None,
            target: target.wire().into(),
            size: 23,
            archive_sha256: "1".repeat(64),
        },
        None,
    )
    .unwrap()
}

#[test]
fn built_in_packages_load_until_disabled() {
    let home = workspace();
    let user = workspace();
    let target = Target::host().unwrap();
    let pick = || {
        super::super::pick(
            &home.0,
            &user.0,
            None,
            ConfigSources {
                global: true,
                project: true,
            },
            None,
            (false, true),
        )
        .unwrap()
    };
    let reviewed = pick();
    assert!(reviewed.failed.is_empty());
    let names: Vec<_> = reviewed.snapshots.iter().map(Snapshot::name).collect();
    assert_eq!(
        names,
        [
            "vis-lang-clojure",
            "vis-lang-javascript",
            "vis-lang-python",
            "vis-lang-rust"
        ]
    );
    for row in &reviewed.snapshots {
        assert!(row.native_entry.is_none());
        assert!(row.built_in.is_some());
        assert!(row.programs.is_empty());
    }
    disable_built_ins(&home.0, target);
    assert!(pick().snapshots.is_empty());
}

#[test]
fn native_selection_prefers_project_and_refuses_a_changed_tree() {
    let home = workspace();
    let project = workspace();
    let source = workspace();
    let target = Target::host().unwrap();
    let pick = || {
        super::super::pick(
            &home.0,
            &home.0,
            Some(&project.0),
            ConfigSources {
                global: true,
                project: true,
            },
            None,
            (false, true),
        )
        .unwrap()
    };
    disable_built_ins(&home.0, target);
    native::publish_in(
        &home.0,
        &home.0.join("extensions"),
        &review_tree(&source.0, "1.0.0", target),
        Change::Install,
    )
    .unwrap();
    let directory = project.0.join(".vis/extensions");
    native::publish_in(
        &home.0,
        &directory,
        &review_tree(&source.0, "1.1.0", target),
        Change::Install,
    )
    .unwrap();
    let reviewed = pick();
    assert!(reviewed.failed.is_empty());
    assert_eq!(reviewed.snapshots.len(), 1);
    assert!(reviewed.snapshots[0].project);
    let pin = &reviewed.snapshots[0].host_programs["true"];
    assert_eq!(approval::executable(&pin.path).unwrap().1, pin.sha256);
    assert!(reviewed.snapshots[0].programs.is_empty());
    fs::write(
        native::base(&directory, target).join("greet/1.1.0/bin/greet"),
        "changed",
    )
    .unwrap();
    let reviewed = pick();
    assert_eq!(reviewed.failed.len(), 1);
    assert_eq!(
        reviewed.snapshots[0].declaration.version.as_deref(),
        Some("1.0.0")
    );
}

#[test]
fn a_linked_vis_home_takes_native_packages() {
    // User report: with VIS_HOME under /tmp on macOS, a link to /private/tmp,
    // install said "The extension snapshot changed or exceeds its limits."
    let real = workspace();
    let link = workspace();
    let source = workspace();
    let linked = link.0.join("home");
    std::os::unix::fs::symlink(&real.0, &linked).unwrap();
    let target = Target::host().unwrap();
    let review = review_tree(&source.0, "1.0.0", target);
    let given = linked.join(".vis");
    assert!(
        native::publish_in(&given, &given.join("extensions"), &review, Change::Install).is_err()
    );
    let home = crate::host::extensions::package::resolved(&given);
    assert_eq!(home, real.0.join(".vis"));
    native::publish_in(&home, &home.join("extensions"), &review, Change::Install).unwrap();
}

#[test]
fn the_same_bytes_reinstall_from_another_source() {
    // A direct release link and another explicit source can contain the same archive.
    let home = workspace();
    let source = workspace();
    let target = Target::host().unwrap();
    let directory = home.0.join("extensions");
    let link = review_tree(&source.0, "1.0.0", target);
    let missing = native::publish_in(&home.0, &directory, &link, Change::Update).unwrap_err();
    assert!(missing.to_string().contains("No active installation"));
    native::publish_in(&home.0, &directory, &link, Change::Install).unwrap();
    native::publish_in(&home.0, &directory, &link, Change::Update).unwrap();
    let base = native::base(&directory, target);
    native::remove(&base, "greet").unwrap();
    let mut release = review_tree(&source.0, "1.0.0", target);
    release.archive.source = "github:example/greet@v1.0.0".into();
    release.archive.release = Some("v1.0.0".into());
    native::publish_in(&home.0, &directory, &release, Change::Install).unwrap();
    assert_eq!(
        pointer(&base.join("greet"), "current").unwrap().as_deref(),
        Some("1.0.0")
    );
    let mut changed = review_tree(&source.0, "1.0.0", target);
    changed.archive.archive_sha256 = "2".repeat(64);
    assert!(native::publish_in(&home.0, &directory, &changed, Change::Install).is_err());
}

#[tokio::test]
async fn identity_extensions_ignore_external_packages_across_jail_changes() {
    let (home, source) = (workspace(), workspace());
    let target = Target::host().unwrap();
    let review = review_tree(&source.0, "1.0.0", target);
    native::publish_in(
        &home.0,
        &home.0.join("extensions"),
        &review,
        Change::Install,
    )
    .unwrap();
    let runtime = Arc::new(session_only(target, &home.0));
    let (store, opened, _worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = store.with_identity(true);
    for enabled in [false, true, false] {
        fs::write(
            home.0.join("config.yml"),
            format!("jail:\n  enabled: {enabled}\n"),
        )
        .unwrap();
        let host = HostContext {
            store: store.clone(),
            session: "identity".into(),
            attachments: Default::default(),
            gateway: Default::default(),
        };
        let (extensions, rows, failed) = Extensions::load_report(
            home.0.clone(),
            None,
            &source.0,
            ConfigSources {
                global: true,
                project: false,
            },
            runtime.clone(),
            host,
        )
        .await
        .unwrap();
        assert!(failed.is_empty(), "{failed:?}");
        assert_eq!(extensions.workers.len(), built_in::versions().count());
        assert!(rows.iter().all(|row| built_in::reserved(&row.name)));
    }
}

/// The tool of the client hid the tool of the extension, and nobody was told.
#[tokio::test]
async fn an_extension_does_not_take_a_tool_name_from_a_client() {
    use vis_gateway_core::{Gateway, extensions::Names, ports::Readiness, testing};

    let (home, source) = (workspace(), workspace());
    let target = Target::host().unwrap();
    disable_built_ins(&home.0, target);
    let review = review_tree(&source.0, "1.0.0", target);
    native::publish_in(
        &home.0,
        &home.0.join("extensions"),
        &review,
        Change::Install,
    )
    .unwrap();
    let runtime = Arc::new(session_only(target, &home.0));
    let (store, opened, _worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let ports = vis_gateway_core::Ports {
        clock: Arc::new(testing::ManualClock::default()),
        random: Arc::new(testing::CountedIds::default()),
        spawner: Arc::new(testing::InlineSpawner),
    };
    let config = vis_gateway_core::Config::default();
    let gateway = Gateway::with_services(config, ports, Readiness::Ready, Default::default());
    let gateway = Arc::new(gateway);
    let clients = &gateway.services().client_extensions;
    let manifest = json!({"extensions":[{"name":"notes", "description":"Notes.",
        "alias":"notes", "symbols":[{"name":"example.greet", "tag":"observation",
            "hidden":false, "doc":"Greet.", "params":[], "varargs":false,
            "contract":{"version":1, "name":"example.greet", "tag":"observation",
                "description":"Greet.", "signature":"()", "parameters":[],
                "returns":{"kind":"any", "name":"Any"}}}]}]});
    clients
        .register("one".into(), "app".into(), manifest, &Names::default())
        .unwrap();
    let realm = ConfigSources {
        global: true,
        project: false,
    };
    let failure = async || {
        let host = HostContext {
            store: store.clone(),
            session: "one".into(),
            attachments: Default::default(),
            gateway: Arc::downgrade(&gateway),
        };
        let home = home.0.clone();
        let load = Extensions::load_report(home, None, &source.0, realm, runtime.clone(), host);
        let (_, loaded, failed) = load.await.unwrap();
        assert!(loaded.is_empty());
        let [failure] = failed.as_slice() else {
            panic!("{failed:?}")
        };
        assert_eq!(failure.label(), "greet");
        failure.error.clone()
    };
    assert_eq!(
        failure().await,
        "The tool name `example.greet` is taken: the client extension `notes` has the tool `example.greet` until its client leaves. Rename the tool, or reload the extensions after that."
    );
    // The extension that did not load holds no name, so the client can declare its tools again.
    let names = async |tools: Vec<HeldTool>| {
        let mut names = Names {
            tools,
            ..Names::default()
        };
        let (home, runtime) = (home.0.clone(), runtime.clone());
        Extensions::declared_names(&store, home, None, &source.0, realm, runtime, &mut names)
            .await
            .unwrap();
        (names.extensions, names.tools.len())
    };
    assert_eq!(names(clients.held_tools("one")).await, (vec![], 1));
    clients.detach_session("one");
    assert_eq!(names(vec![]).await, (vec!["greet".to_owned()], 1));
    // Now the load starts the worker, which is not a program here.
    let why = failure().await;
    assert!(!why.contains("is taken"), "{why}");
}

#[tokio::test]
#[ignore = "needs the built SDK greet example, vis-agent, a language runtime and jail resources"]
async fn install_native_greet_for_language_and_session_only_runtimes() {
    let home = workspace();
    let resources = path("VIS_GATEWAY_RESOURCES");
    fs::write(home.0.join("config.yaml"), "jail:\n  enabled: true\n").unwrap();
    let installed = install(&home.0);
    let target = Target::host().unwrap();
    assert_eq!(
        native::read(&home.0, &installed, &installed, target)
            .unwrap()
            .0
            .name,
        "greet"
    );
    let language_runtime = Package::read_at(&path("VIS_TEST_NATIVE_RUNTIME"), target).unwrap();
    let fixture = session_only(target, &home.0);
    let (store, opened, _) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    async {
        for runtime in [Arc::new(language_runtime), Arc::new(fixture)] {
            let extensions = load(&home.0, &resources, runtime.clone(), store.clone()).await;
            greet(&extensions).await;
            cancel(&extensions).await;
            let extensions = load(&home.0, &resources, runtime.clone(), store.clone()).await;
            greet(&extensions).await;
            extensions.retire();
            assert!(!extensions.workers[0].peer.is_active());
            greet(&load(&home.0, &resources, runtime, store.clone()).await).await;
        }
        fs::write(installed.join("vis-extension.json"), "{}").unwrap();
        assert!(native::read(&home.0, &installed, &installed, target).is_err());
        crate::server::stop_detached().await;
    }
    .await;
}
