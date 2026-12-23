//! Exercise SDK services across calls to a jailed extension.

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
#[ignore = "Needs a staged session package and jail resources"]
async fn staged_sdk_services_in_jail() {
    tokio::task::LocalSet::new()
        .run_until(check_services())
        .await;
}

async fn check_services() {
    let source = PathBuf::from(env::var_os("VIS_TEST_SESSION_PACKAGE").unwrap());
    let resources = PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").unwrap());
    let target = Target::host().unwrap();
    let package = Package::read_at(&source, target).unwrap();
    let descriptor = package.descriptor();
    let id = &descriptor.id;
    let uuid = crate::server::NativeRandom.uuid().unwrap();
    let scratch = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(&uuid)).unwrap());
    let home = create_dir(&scratch.0.join("home")).unwrap();
    crate::host::runtime::proof::disable_compiler_workers(&home, &[]);
    write(&home.join("config.yml"), &json!({"jail":{"enabled":true}})).unwrap();
    let directory = create_dir(&home.join("runtimes").join(id))
        .unwrap()
        .join(&descriptor.version);
    copy(&source, &directory);
    let runtime = Package::read_at(&directory, target).unwrap();
    let project = create_dir(&scratch.0.join("project")).unwrap();
    write(
        &project.join("vis-extension.json"),
        &json!({
            "contract_version": 2,
            "name": "sdkservices",
            "version": "1.0.0",
            "description": "Read and write host state.",
            "category": "tools",
            "implementations": {(id): "extension.py"},
            "tools": [
                {
                    "id":"save", "doc":"Save a message.",
                    "parameters":[{"name":"message","type":"string","required":true}],
                    "result":{"type":"string"}
                },
                {
                    "id":"load", "doc":"Take the saved message.", "parameters":[],
                    "result":{"type":"string"}
                }
            ]
        }),
    )
    .unwrap();
    fs::write(
        project.join("extension.py"),
        r#"from blockether import vis
from blockether.vis import aio

ext = vis.Extension()

@ext.tool
async def save(message: str) -> str:
    await aio.state.set("message", message)
    return vis.Session.current().id

@ext.tool
async def load() -> str:
    return await aio.state.pop("message", "missing")
"#,
    )
    .unwrap();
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
        session: uuid.clone(),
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
    assert!(
        extensions.contains("sdkservices/save"),
        "{:?}",
        extensions.names().collect::<Vec<_>>()
    );
    let call = |name, kwargs| {
        extensions.call(
            name,
            serde_json::from_value::<HostArguments>(json!({"args":[], "kwargs":kwargs})).unwrap(),
        )
    };
    assert_eq!(
        call("sdkservices/save", json!({"message":"Zażółć"}))
            .await
            .unwrap(),
        json!(uuid)
    );
    assert_eq!(
        call("sdkservices/load", json!({})).await.unwrap(),
        json!("Zażółć")
    );
    assert_eq!(
        call("sdkservices/load", json!({})).await.unwrap(),
        json!("missing")
    );
    drop(extensions);
    worker.join().unwrap();
}
