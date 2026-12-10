use super::*;
use crate::archive::write::{self, Entry};
use serde_json::{Value, json};
use std::io::{BufRead, BufReader, Write};
use std::net::TcpListener;

fn archive(entry: &str) -> Vec<u8> {
    let mut declaration: Value = serde_json::from_str(include_str!(
        "../../../../../contract/fixtures/extension-native.json"
    ))
    .unwrap();
    let worker = if cfg!(windows) {
        "bin/greet.exe"
    } else {
        "bin/greet"
    };
    declaration["implementations"]["native"]["entry"] = json!(worker);
    write::zip(
        &[
            Entry {
                name: "vis-extension.json",
                executable: false,
                data: declaration.to_string().as_bytes(),
            },
            Entry {
                name: if entry.is_empty() { worker } else { entry },
                executable: true,
                data: b"not runnable as a program",
            },
        ],
        false,
    )
}

fn manifest(target: Target, zip: &[u8]) -> Value {
    let digest = ring::digest::digest(&ring::digest::SHA256, zip);
    json!({"id":"greet", "version":"1.0.0", "protocol":{"min":1,"max":1}, "packages":[{
        "target":target.tag(), "url":"greet.zip", "format":"zip", "sha256":package_fetch::hex(digest.as_ref()), "size":zip.len()
    }]})
}

fn inspect_local(doc: &Value, bytes: Option<&[u8]>) -> io::Result<Review> {
    let target = Target::host().unwrap();
    let stage = Stage::new(&std::env::temp_dir())?;
    let file = stage.0.join(ASSET);
    fs::write(&file, doc.to_string())?;
    if let Some(bytes) = bytes {
        fs::write(stage.0.join("greet.zip"), bytes)?;
    }
    let options = Options {
        hash: None,
        allow_http: false,
    };
    prepare(file.to_str().unwrap(), options, &stage.0, target).map(|(review, _)| review)
}

#[test]
fn local_manifest_reviews_without_running_the_worker() {
    let zip = archive("");
    let doc = manifest(Target::host().unwrap(), &zip);
    let checked = inspect_local(&doc, Some(&zip)).unwrap();
    assert_eq!(checked.name, "greet");
    assert_eq!(checked.archive.archive_sha256, doc["packages"][0]["sha256"]);
    let mut out = Vec::new();
    review::summary(&mut out, &checked, false).unwrap();
    let out = String::from_utf8(out).unwrap();
    assert!(out.contains(&checked.tree_sha256));
    assert!(out.contains("Filesystem grants: []"));
}

#[test]
fn target_and_protocol_fail_before_the_archive_is_read() {
    let zip = archive("");
    let mut doc = manifest(Target::host().unwrap(), &zip);
    doc["protocol"] = json!({"min":2,"max":2});
    let error = inspect_local(&doc, None).err().unwrap();
    assert!(error.to_string().contains("protocol"));
    doc["protocol"] = json!({"min":1,"max":1});
    doc["packages"] = json!([]);
    let error = inspect_local(&doc, None).err().unwrap();
    assert_eq!(error.kind(), io::ErrorKind::Other);
    doc["signature"] = json!("reserved");
    assert!(
        inspect_local(&doc, None)
            .err()
            .unwrap()
            .to_string()
            .contains("signature")
    );
}

#[test]
fn mismatched_sizes_digests_and_unsafe_paths_are_refused() {
    let zip = archive("");
    let target = Target::host().unwrap();
    let mut doc = manifest(target, &zip);
    doc["packages"][0]["sha256"] = json!("0".repeat(64));
    assert!(
        inspect_local(&doc, Some(&zip))
            .err()
            .unwrap()
            .to_string()
            .contains("SHA-256")
    );
    let mut doc = manifest(target, &zip);
    doc["packages"][0]["size"] = json!(zip.len() + 1);
    assert!(
        inspect_local(&doc, Some(&zip))
            .err()
            .unwrap()
            .to_string()
            .contains("size")
    );
    let zip = archive("../outside");
    assert!(inspect_local(&manifest(target, &zip), Some(&zip)).is_err());
}

#[test]
fn local_http_resolves_relative_archive_and_redacts_query() {
    let target = Target::host().unwrap();
    let zip = archive("");
    let manifest = manifest(target, &zip).to_string();
    let server = TcpListener::bind("127.0.0.1:0").unwrap();
    let address = server.local_addr().unwrap();
    let worker = std::thread::spawn(move || {
        for (request, body) in [
            (
                "/nested/vis-extension-release.json?token=hidden",
                manifest.as_bytes(),
            ),
            ("/nested/greet.zip", &zip),
        ] {
            let (mut client, _) = server.accept().unwrap();
            let mut reader = BufReader::new(&mut client);
            let mut line = String::new();
            reader.read_line(&mut line).unwrap();
            assert_eq!(line.trim(), format!("GET {request} HTTP/1.1"));
            loop {
                line.clear();
                reader.read_line(&mut line).unwrap();
                if line.trim().is_empty() {
                    break;
                }
            }
            write!(
                client,
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                body.len()
            )
            .unwrap();
            client.write_all(body).unwrap();
        }
    });
    let stage = Stage::new(&std::env::temp_dir()).unwrap();
    let url = format!("http://{address}/nested/{ASSET}");
    let (review, insecure) = prepare(
        &format!("{url}?token=hidden"),
        Options {
            hash: None,
            allow_http: true,
        },
        &stage.0,
        target,
    )
    .unwrap();
    assert!(insecure);
    assert_eq!(review.archive.source, url);
    worker.join().unwrap();
}
