use super::*;
use crate::archive::write::{self, Entry};
use ring::digest::SHA256;
use serde_json::{Value, json};
use std::path::PathBuf;
use std::{net::TcpListener, thread};

const RELEASE: &str = include_str!("../../../../../contract/fixtures/runtime-release.json");
const PACKAGE: &str = include_str!("../../../../../contract/fixtures/runtime-package.json");

fn fixture() -> Value {
    let mut doc: Value = serde_json::from_str(RELEASE).unwrap();
    doc["protocol"] = json!({"min":2,"max":2});
    doc
}

fn archive(version: &str, body: &[u8]) -> Vec<u8> {
    let mut descriptor: Value = serde_json::from_str(PACKAGE).unwrap();
    descriptor = descriptor["valid"]["Session role only"]["value"].clone();
    descriptor["version"] = json!(version);
    descriptor["descriptor_version"] = json!(3);
    descriptor
        .as_object_mut()
        .unwrap()
        .remove("protocol_version");
    descriptor["protocols"] = json!({"session": 2});
    descriptor["session"]["state"] = json!({"format_id": "fixture", "format_version": 1});
    write::zip(
        &[
            Entry {
                name: "vis-runtime.json",
                executable: false,
                data: descriptor.to_string().as_bytes(),
            },
            Entry {
                name: "bin/toy",
                executable: true,
                data: body,
            },
        ],
        false,
    )
}

fn release(stage: &Stage, version: &str, body: &[u8]) -> PathBuf {
    let zip = archive(version, body);
    let asset = stage.0.join("toy.zip");
    fs::write(&asset, &zip).unwrap();
    let mut doc = fixture();
    doc["id"] = json!("toy");
    doc["version"] = json!(version);
    doc["packages"][0] = json!({
        "target": target().unwrap().wire(), "url":"./toy.zip", "format":"zip",
        "sha256": crate::package_fetch::hex(ring::digest::digest(&SHA256, &zip).as_ref()), "size": zip.len(),
    });
    let manifest = stage.0.join(ASSET);
    fs::write(&manifest, doc.to_string()).unwrap();
    manifest
}

fn local_prepare(
    home: &Path,
    manifest: &Path,
    update: Option<(&str, &str)>,
) -> io::Result<(Stage, Package, ApprovedRelease)> {
    let stage = Stage::new(home)?;
    let (package, receipt, _) = prepare(
        manifest.to_str().unwrap(),
        &Options::default(),
        &stage,
        target()?,
        update,
    )?;
    Ok((stage, package, receipt))
}

#[test]
fn local_manifest_installs_and_removes_without_selecting_a_fallback() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let fixture = Stage::new(&home.0).unwrap();
    let manifest = release(&fixture, "1.0.0", b"worker one");
    let (_stage, package, approval) = local_prepare(&home.0, &manifest, None).unwrap();
    assert!(runtime_store::publish(&home.0, None, &package, approval, None).unwrap());
    let manifest = release(&fixture, "2.0.0", b"worker two");
    let (_stage, package, approval) =
        local_prepare(&home.0, &manifest, Some(("toy", "1.0.0"))).unwrap();
    assert!(runtime_store::publish(&home.0, None, &package, approval, Some("1.0.0")).unwrap());
    let rows = runtime_store::list(&home.0, None, target().unwrap()).unwrap();
    let [old, new] = rows.as_slice() else {
        panic!("expected two packages")
    };
    assert!(!old.selected);
    assert!(new.selected);
    let manifest = release(&fixture, "1.0.0", b"worker one");
    let (_stage, package, approval) = local_prepare(&home.0, &manifest, None).unwrap();
    assert!(runtime_store::publish(&home.0, None, &package, approval.clone(), None).is_err());
    runtime_store::remove(&home.0, None, "toy", "2.0.0").unwrap();
    let rows = runtime_store::list(&home.0, None, target().unwrap()).unwrap();
    assert_eq!(rows.len(), 1);
    assert!(!rows.first().unwrap().selected);
    let bundle = home.0.join("bundle");
    let version = bundle.join("runtimes/toy/1.0.0");
    fs::create_dir_all(&version).unwrap();
    fs::write(version.join("vis-runtime.json"), "{}").unwrap();
    assert!(runtime_store::publish(&home.0, Some(&bundle), &package, approval, None).unwrap());
    assert_eq!(
        runtime_store::current(&home.0, "toy").unwrap().unwrap().0,
        "1.0.0"
    );
}

#[test]
fn existing_tree_cannot_be_replaced_and_only_managed_releases_can_be_removed() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let fixture = Stage::new(&home.0).unwrap();
    let manifest = release(&fixture, "1.0.0", b"worker one");
    let (_stage, package, approval) = local_prepare(&home.0, &manifest, None).unwrap();
    assert!(runtime_store::publish(&home.0, None, &package, approval, None).unwrap());
    let (_stage, package, approval) = local_prepare(&home.0, &manifest, None).unwrap();
    assert!(!runtime_store::publish(&home.0, None, &package, approval, None).unwrap());
    let manifest = release(&fixture, "1.0.0", b"different bytes");
    let (_stage, package, approval) = local_prepare(&home.0, &manifest, None).unwrap();
    assert!(runtime_store::publish(&home.0, None, &package, approval, None).is_err());
    let bundle = home.0.join("bundle");
    let package_dir = bundle.join("runtimes/toy/1.0.0");
    fs::create_dir_all(&package_dir).unwrap();
    fs::write(package_dir.join("vis-runtime.json"), "{}").unwrap();
    let error = runtime_store::remove(&home.0, Some(&bundle), "toy", "1.0.0").unwrap_err();
    assert!(error.to_string().contains("bundle"));
    let store = home.0.join("runtimes");
    let installed = Package::resolve_at(&home.0, "toy", "1.0.0", target().unwrap()).unwrap();
    installed.review(&store).unwrap();
    fs::write(installed.root().join("bin/toy"), b"new bytes").unwrap();
    let reloaded = Package::resolve_at(&home.0, "toy", "1.0.0", target().unwrap()).unwrap();
    assert!(reloaded.review(&store).is_err());
    runtime_store::remove(&home.0, None, "toy", "1.0.0").unwrap();
}

#[test]
fn platform_protocol_preflight_accepts_each_wire() {
    assert!(runtime_store::supports_protocol_range(1, 1));
    assert!(runtime_store::supports_protocol_range(2, 2));
    assert!(!runtime_store::supports_protocol_range(2, 1));
}

#[test]
fn target_and_protocol_preflight_precede_archive_io() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let path = home.0.join(ASSET);
    let mut doc = fixture();
    doc["packages"][0]["target"] = json!(if target().unwrap().wire() == "darwin-arm64" {
        "linux-x64"
    } else {
        "darwin-arm64"
    });
    fs::write(&path, doc.to_string()).unwrap();
    assert!(
        local_prepare(&home.0, &path, None)
            .err()
            .unwrap()
            .to_string()
            .contains("platform")
    );
    doc["protocol"] = json!({"min":255,"max":255});
    fs::write(&path, doc.to_string()).unwrap();
    assert!(
        local_prepare(&home.0, &path, None)
            .err()
            .unwrap()
            .to_string()
            .contains("protocol")
    );
    doc["signature"] = Value::Null;
    fs::write(&path, doc.to_string()).unwrap();
    assert!(
        local_prepare(&home.0, &path, None)
            .err()
            .unwrap()
            .to_string()
            .contains("signature")
    );
}

#[test]
fn integrity_and_unsafe_paths_are_rejected() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let path = release(&home, "1.0.0", b"all bytes");
    let mut doc: Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    doc["packages"][0]["sha256"] = json!("0".repeat(64));
    fs::write(&path, doc.to_string()).unwrap();
    assert!(
        local_prepare(&home.0, &path, None)
            .err()
            .unwrap()
            .to_string()
            .contains("SHA-256")
    );
    doc["packages"][0]["size"] = json!(200_000);
    fs::write(&path, doc.to_string()).unwrap();
    assert!(
        local_prepare(&home.0, &path, None)
            .err()
            .unwrap()
            .to_string()
            .contains("size")
    );
    for name in ["../escape", "bin/aux.txt", "bin/name.", "A\0B"] {
        let unsafe_zip = write::zip(
            &[Entry {
                name,
                executable: false,
                data: b"bytes",
            }],
            false,
        );
        let file = home.0.join("bad.zip");
        fs::write(&file, unsafe_zip).unwrap();
        assert!(
            archive::extract_package(&file, &home.0.join("bad"), true).is_err(),
            "{name:?}"
        );
    }
}

#[test]
fn bare_archive_and_local_file_url() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let path = home.0.join("asset-without-extension");
    let bytes = archive("1.0.0", b"worker");
    fs::write(&path, &bytes).unwrap();
    let url = url::Url::from_file_path(&path).unwrap();
    assert!(
        prepare(
            url.as_str(),
            &Options::default(),
            &home,
            target().unwrap(),
            None
        )
        .is_err()
    );
    let hash = crate::package_fetch::hex(ring::digest::digest(&SHA256, &bytes).as_ref());
    let options = Options {
        hash: Some(&hash),
        ..Options::default()
    };
    let (_, receipt, _) = prepare(url.as_str(), &options, &home, target().unwrap(), None).unwrap();
    assert_eq!(receipt.archive_sha256.to_string(), hash);
}

#[test]
fn local_http_resolves_against_redirect_and_redacts_query() {
    let home = Stage::new(&std::env::temp_dir()).unwrap();
    let file = release(&home, "1.0.0", b"worker");
    let body = fs::read(file).unwrap();
    let zip = fs::read(home.0.join("toy.zip")).unwrap();
    let server = TcpListener::bind("127.0.0.1:0").unwrap();
    let addr = server.local_addr().unwrap();
    let url = format!("http://{addr}/start?secret=hidden");
    let result = prepare(&url, &Options::default(), &home, target().unwrap(), None);
    assert!(result.err().unwrap().to_string().contains("--allow-http"));
    let worker = thread::spawn(move || {
        for (requested, response, body) in [
            (
                "/start?secret=hidden",
                "302 Found\r\nLocation: /nested/manifest",
                Vec::new(),
            ),
            ("/nested/manifest", "200 OK", body),
            ("/nested/toy.zip", "200 OK", zip),
        ] {
            let (mut peer, _) = server.accept().unwrap();
            let mut reader = io::BufReader::new(&mut peer);
            let mut line = String::new();
            use std::io::BufRead as _;
            reader.read_line(&mut line).unwrap();
            assert_eq!(line.trim(), format!("GET {requested} HTTP/1.1"));
            loop {
                line.clear();
                reader.read_line(&mut line).unwrap();
                if line.trim().is_empty() {
                    break;
                }
            }
            write!(
                peer,
                "HTTP/1.1 {response}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                body.len()
            )
            .unwrap();
            peer.write_all(&body).unwrap();
        }
    });
    let stage = Stage::new(&home.0).unwrap();
    let opt = Options {
        allow_http: true,
        ..Options::default()
    };
    let (_, receipt, insecure) = prepare(&url, &opt, &stage, target().unwrap(), None).unwrap();
    assert!(insecure && receipt.source_redacted);
    assert_eq!(receipt.source, format!("http://{addr}/start"));
    worker.join().unwrap();
}

#[test]
fn every_declared_role_must_fit_the_release_range() {
    let mut m: Manifest = serde_json::from_value(fixture()).unwrap();
    let data: Value = serde_json::from_str(PACKAGE).unwrap();
    let mut d = data["valid"]["The roles can use different hosts"]["value"].clone();
    d["id"] = json!(m.id);
    d["descriptor_version"] = json!(3);
    d.as_object_mut().unwrap().remove("protocol_version");
    d["protocols"] = json!({"session":2,"extension":1});
    let descriptor: Descriptor = serde_json::from_value(d).unwrap();
    assert!(m.check_descriptor(&descriptor).is_err());
    m.protocol.min = 1;
    m.check_descriptor(&descriptor).unwrap();
}
