//! Exercise the installed package path with a released worker.

use super::*;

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
