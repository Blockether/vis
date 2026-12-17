//! Exercise the same SDK package through the gateway installer and jailed worker.

use super::*;
use crate::store::NativeStore;
use std::sync::Arc;
use vis_guest::{HostArguments, native::Target};

fn copy(source: &Path, destination: &Path) {
    assert!(
        std::process::Command::new("cp")
            .arg("-Rp")
            .arg(source)
            .arg(destination)
            .status()
            .unwrap()
            .success()
    );
}

#[tokio::test]
#[ignore = "Needs a staged Python or MicroPython package and jail resources"]
async fn staged_sdk_greeter_in_jail() {
    tokio::task::LocalSet::new()
        .run_until(check_greeter())
        .await;
}

async fn check_greeter() {
    let source = PathBuf::from(env::var_os("VIS_TEST_SESSION_PACKAGE").unwrap());
    let resources = PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").unwrap());
    let target = Target::host().unwrap();
    let package = Package::read_at(&source, target).unwrap();
    let descriptor = package.descriptor();
    let id = &descriptor.id;
    if id == "micropython" {
        // The old standalone worker can also greet without loading the shared SDK.
        let commands = descriptor.commands.as_ref().unwrap();
        let args = commands.extension.as_ref().unwrap();
        assert!(
            args.windows(2)
                .any(|pair| pair == ["--sdk", "${runtime_dir}/portable/sdk"])
        );
    }
    let uuid = crate::server::NativeRandom.uuid().unwrap();
    let scratch = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(&uuid)).unwrap());
    let home = create_dir(&scratch.0.join("home")).unwrap();
    write(&home.join("config.yml"), &json!({"jail":{"enabled":true}})).unwrap();
    let directory = create_dir(&home.join("runtimes").join(id))
        .unwrap()
        .join(&descriptor.version);
    copy(&source, &directory);
    let runtime = Package::read_at(&directory, target).unwrap();
    let fixture = env::current_dir()
        .unwrap()
        .ancestors()
        .map(|dir| dir.join("crates/gateway/vis-python-runtime/test/fixtures/sdk-greeter"))
        .find(|path| path.is_dir())
        .unwrap();
    let project = scratch.0.join("project");
    copy(&fixture, &project);
    // Both runtimes execute the original Python entry and its src/ module.
    let manifest = project.join("vis-extension.json");
    let mut declaration = document(&manifest, 128 * 1024).unwrap();
    declaration["implementations"][id] = json!("extension.py");
    fs::write(manifest, declaration.to_string()).unwrap();
    let installer = InstallHost {
        home: &home,
        user: &scratch.0,
        resources: &resources,
        catalog: &home.join("extension-approvals"),
        runtime: interpreter::bind(runtime, &json!({})).unwrap(),
        artifact_limit: approval::ARTIFACT_LIMIT,
    };
    installer
        .install_with(
            &home.join("extensions/.runtimes").join(id),
            &project,
            InstallOptions::default(),
        )
        .unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = session::HostContext {
        store,
        session: uuid,
        attachments: Default::default(),
        gateway: Default::default(),
    };
    let (extensions, _, failures) = session::Extensions::load_report(
        home.clone(),
        None,
        &resources,
        ConfigSources::default(),
        Arc::new(installer.runtime),
        host,
    )
    .await
    .unwrap();
    assert!(
        failures.is_empty(),
        "{:?}",
        failures
            .iter()
            .map(|f| (&f.extension, &f.error))
            .collect::<Vec<_>>()
    );
    let greet = |kwargs| {
        extensions.call(
            "greetings.greet",
            serde_json::from_value::<HostArguments>(json!({"args":[], "kwargs":kwargs})).unwrap(),
        )
    };
    // A flattened object loses the record type when returned to the caller.
    let record = |text: &str, length: u32| {
        json!({
            "__vis_object__": "Greeting", "__vis_attrs__": {"text":text, "length":length}
        })
    };
    assert_eq!(
        greet(json!({"name":"Ada"})).await.unwrap(),
        record("Hello, Ada", 10)
    );
    assert_eq!(
        greet(json!({"name":"Ada","prefix":null,"ending":["!","?"]}))
            .await
            .unwrap(),
        record("Ada!?", 5)
    );
    assert!(
        greet(json!({"name":"Ada","suffix":[],"ending":[]}))
            .await
            .is_err()
    );
    drop(extensions);
    worker.join().unwrap();
}
