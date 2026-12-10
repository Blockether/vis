//! Exercise the installed package path with a released worker.

use super::*;
use std::sync::Arc;
use vis_guest::HostArguments;
use vis_guest::native::Target;

#[test]
fn a_runtime_uses_its_declared_regular_entry_only() {
    let id = crate::server::NativeRandom.uuid().unwrap();
    let scratch = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(id)).unwrap());
    let source = &scratch.0;
    fs::write(source.join("default.src"), "not the entry").unwrap();
    let declaration =
        json!({"implementations":{"test":"declared.src#handler","other":"default.src"}});
    assert!(declared_entry(source, &declaration, "missing").is_err());
    assert!(declared_entry(source, &declaration, "test").is_err());
    symlink("default.src", source.join("declared.src")).unwrap();
    assert!(declared_entry(source, &declaration, "test").is_err());
    fs::remove_file(source.join("declared.src")).unwrap();
    fs::write(source.join("declared.src"), "the entry").unwrap();
    assert_eq!(
        declared_entry(source, &declaration, "test").unwrap(),
        ("declared.src#handler", "declared.src")
    );
}

#[test]
fn prepared_artifact_limits_count_each_file_and_directory() {
    let id = crate::server::NativeRandom.uuid().unwrap();
    let scratch = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(id)).unwrap());
    let source = create_dir(&scratch.0.join("source")).unwrap();
    let directory = create_dir(&source.join("state")).unwrap();
    let first = directory.join("first");
    let second = directory.join("second");
    fs::write(&first, "first").unwrap();
    fs::write(&second, "second").unwrap();
    let paths = vec![first, second];
    let output = |dir: &str| create_dir(&scratch.0.join(dir)).unwrap();
    for (limits, expected) in [((3, 10), "byte limit"), ((2, 11), "entry limit")] {
        let error = copy_paths(&source, &output(expected), paths.clone(), limits).unwrap_err();
        assert!(error.to_string().contains(expected));
    }
    let artifact = copy_paths(&source, &output("accepted"), paths, (3, 11)).unwrap();
    let dropped = "state/hook.pth";
    let artifact = dropped_files(artifact, Some(vec![dropped.into()])).unwrap();
    assert_eq!(
        serde_json::to_value(artifact).unwrap(),
        json!({
            "bytes":11,"entries":3,"largest_file_bytes":6,"dropped_files":[dropped]
        })
    );
    assert!(!output("accepted").join(dropped).exists());
    let global = json!({"extension_artifact_limits":{"max_bytes":0,"max_entries":2}});
    assert_eq!(artifact_limit(&global).unwrap(), (2, 0));
    assert_eq!(
        artifact_limit(&Value::Null).unwrap(),
        approval::ARTIFACT_LIMIT
    );
}

#[test]
#[ignore = "tools/e2e/extensions.py supplies a Git server and the released runtime"]
fn reviewed_git_install() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Run the extension proof script"));
    let home = path("VIS_HOME");
    let user = path("HOME");
    let runtime = Package::resolve_at(
        &home,
        &env::var("VIS_TEST_EXTENSION_RUNTIME").unwrap(),
        &env::var("VIS_TEST_EXTENSION_RUNTIME_VERSION").unwrap(),
        Target::host().unwrap(),
    )
    .unwrap();
    let catalog = home.join("extension-approvals");
    let resources = path("VIS_GATEWAY_RESOURCES");
    let store = path("VIS_TEST_EXTENSION_GIT_STORE");
    let host = InstallHost {
        home: &home,
        user: &user,
        resources: &resources,
        catalog: &catalog,
        runtime,
        artifact_limit: approval::ARTIFACT_LIMIT,
    };
    let remote = center::Repository::from_source("owner/tool", Some("published"))
        .unwrap()
        .unwrap();
    let file = env::var("VIS_TEST_EXTENSION_GIT_FILE").unwrap();
    let http = env::var("VIS_TEST_EXTENSION_GIT_HTTP").unwrap();
    let name = env::var("VIS_TEST_EXTENSION_GIT_NAME").unwrap();
    let one = env::var("VIS_TEST_EXTENSION_GIT_FIRST").unwrap();
    let two = env::var("VIS_TEST_EXTENSION_GIT_SECOND").unwrap();
    let releases = [(&one, "1.0.0"), (&two, "1.1.0")].map(|(sha, version)| {
        json!({
            "name": name, "version": version, "revision": sha,
            "repository_url": remote.url, "subdirectory": remote.folder, "prerelease": false,
        })
    });
    let mut previous: Option<Value> = None;
    for (revision, row, url, scheme) in [
        (&one, &releases[0], &file, "file"),
        (&two, &releases[1], &http, "http"),
        (&one, &releases[0], &http, "http"),
    ] {
        let (_checkout, source) = remote.checkout_at(revision, url, scheme).unwrap();
        let output = host
            .install_with(
                &store,
                &source,
                InstallOptions {
                    git: Some(GitOrigin {
                        repository: &remote,
                        revision,
                        approved: Some(row),
                    }),
                    expected: Some(Expectation {
                        name: &name,
                        previous: previous.as_ref().and_then(|row| row["version"].as_str()),
                        release: None,
                    }),
                    ..InstallOptions::default()
                },
            )
            .unwrap();
        assert!(output.contains("(github)"), "{output}");
        let active = center::active(&store, &name, None, false).unwrap().unwrap();
        for key in [
            "name",
            "version",
            "revision",
            "repository_url",
            "subdirectory",
        ] {
            assert_eq!(active[key], row[key], "{key}");
        }
        previous = Some(active);
    }
    if store
        .parent()
        .unwrap()
        .join("git/published/extension.py")
        .is_file()
    {}
}

#[tokio::test]
#[ignore = "tools/e2e/extensions.py supplies the approved fixture and the released runtime"]
async fn released_extension_worker() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Run the extension proof script"));
    let runtime = Package::resolve_at(
        &path("VIS_HOME"),
        &env::var("VIS_TEST_EXTENSION_RUNTIME").unwrap(),
        &env::var("VIS_TEST_EXTENSION_RUNTIME_VERSION").unwrap(),
        Target::host().unwrap(),
    )
    .unwrap();
    let (store, opened, _) =
        crate::store::NativeStore::start(":memory:".into(), path("VIS_HOME")).unwrap();
    opened.await.unwrap().unwrap();
    let loaded = session::Extensions::load(
        path("VIS_HOME"),
        Some(env::current_dir().unwrap()),
        &path("VIS_GATEWAY_RESOURCES"),
        ConfigSources {
            global: false,
            project: true,
        },
        Arc::new(runtime),
        session::HostContext {
            store,
            session: "extension-proof".into(),
            attachments: Default::default(),
            gateway: Default::default(),
        },
    )
    .await;
    if env::var_os("VIS_TEST_EXTENSION_DENIED").is_some() {
        assert_eq!(loaded.declarations().count(), 0);
        return;
    }
    assert_eq!(
        loaded
            .declarations()
            .map(|row| row.tool)
            .collect::<Vec<_>>(),
        ["fixture.echo", "hello.greet"]
    );
    let mut description = String::new();
    loaded.description(&mut description);
    assert!(description.contains("hello_greet in a runtime without namespaces"));
    for (target, fields, expected) in [
        ("fixture.echo", json!({"value":"echoed"}), "echoed"),
        (
            "hello.greet",
            json!({"name":"Vis","mark":"?"}),
            "Hello, Vis?",
        ),
        ("hello.greet", json!({"name":"Vis"}), "Hello, Vis!"),
    ] {
        let value = loaded
            .call_cancellable(
                target,
                HostArguments {
                    session: None,
                    args: vec![],
                    kwargs: fields.as_object().cloned(),
                    tool_args: None,
                    call_display: None,
                },
                &Default::default(),
            )
            .await
            .unwrap();
        assert_eq!(value, expected);
    }
}

#[test]
fn a_saved_disable_marker_does_not_change_the_active_link() {
    let id = crate::server::NativeRandom.uuid().unwrap();
    let store = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(id)).unwrap());
    let container = store.0.join("fixture");
    let snapshot = create_dir(&container.join("1.0.0")).unwrap();
    write(
        &snapshot.join("receipt.json"),
        &json!({"name":"fixture","version":"1.0.0"}),
    )
    .unwrap();
    symlink("1.0.0", container.join("current")).unwrap();
    assert!(!disabled(&container));
    fs::write(container.join(".disabled"), []).unwrap();
    assert!(disabled(&container));
    assert_eq!(
        pointer(&container, "current").unwrap().as_deref(),
        Some("1.0.0")
    );
    assert!(snapshot.join("receipt.json").is_file());
    fs::remove_file(container.join(".disabled")).unwrap();
    assert!(!disabled(&container));
}

#[test]
fn the_store_keeps_installed_packages_out_of_git_as_vis_does() {
    let root = Scratch(
        create_dir(
            &env::temp_dir()
                .canonical()
                .unwrap()
                .join(format!("vis-ignore-{}", std::process::id())),
        )
        .unwrap(),
    );
    let destination = root.0.join(".vis/extensions");
    prepare_directory(&destination).unwrap();
    let ignore = destination.join(".gitignore");
    assert_eq!(fs::read_to_string(&ignore).unwrap(), IGNORE_RULES);
    fs::write(&ignore, "own-rule").unwrap();
    prepare_directory(&destination).unwrap();
    prepare_directory(&destination).unwrap();
    assert_eq!(
        fs::read_to_string(&ignore).unwrap(),
        format!("own-rule\n{IGNORE_RULES}")
    );
}
