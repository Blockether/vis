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
        "target":target.wire(), "url":"greet.zip", "format":"zip", "sha256":package_fetch::hex(digest.as_ref()), "size":zip.len()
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
    assert!(out.contains("Plugin files: []") && out.contains("Host programs: none"));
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

#[test]
fn explicit_install_requires_trust_even_with_a_pinned_digest() {
    let (_, Command::Local(LocalCommand::Plugin(Plugin::Install), args)) = vis_cli::parse(
        ["plugin", "install", "./example"]
            .into_iter()
            .map(String::from),
    ) else {
        panic!("expected plugin install");
    };
    let digest = "a".repeat(64);
    let options = Options {
        hash: Some(&digest),
        allow_http: false,
    };
    let error = review_options(&args, options).unwrap_err();
    assert!(error.to_string().contains("--trust"));
}

// Issue #553: after a host program update, `plugin update` refused native packages.
#[test]
fn a_native_update_needs_trust_and_takes_an_archive_digest() {
    let parse = |words: &[&str]| {
        let (_, Command::Local(LocalCommand::Plugin(Plugin::Update), args)) =
            vis_cli::parse(words.iter().map(|word| (*word).to_owned()))
        else {
            panic!("expected plugin update");
        };
        args
    };
    let digest = "a".repeat(64);
    let options = Options {
        hash: Some(&digest),
        allow_http: false,
    };
    let error = review_options(&parse(&["plugin", "update", "./greet.zip"]), options)
        .unwrap_err()
        .to_string();
    assert!(error.contains("--trust"), "{error}");
    let args = parse(&[
        "plugin",
        "update",
        "./greet.zip",
        "--trust",
        "--sha256",
        &digest,
    ]);
    let options = Options {
        hash: args.value(Name::Sha256),
        allow_http: false,
    };
    review_options(&args, options).unwrap();
}

#[test]
fn detects_native_release_links_and_local_declarations() {
    for link in [
        "github:owner/project@v1.0.0",
        "gitlab:group/project",
        "s3://packages/a/index.json",
        "http://127.0.0.1/vis-extension-release.json",
        "file:///tmp/vis-extension-release.json",
    ] {
        assert!(
            matches!(candidate(link, None), Some(Candidate::Release)),
            "{link}"
        );
    }
    let stage = Stage::new(&std::env::temp_dir()).unwrap();
    let source = stage.0.join("tree");
    fs::create_dir(&source).unwrap();
    let declaration = source.join(DECLARATION);
    fs::write(
        &declaration,
        r#"{"implementations":{"example":"extension.py"}}"#,
    )
    .unwrap();
    assert!(candidate(declaration.to_str().unwrap(), None).is_none());
    fs::write(&declaration, r#"{"implementations":{"native":{}}}"#).unwrap();
    let file_url = url::Url::from_file_path(&declaration).unwrap();
    for link in [
        source.to_str().unwrap(),
        declaration.to_str().unwrap(),
        file_url.as_str(),
    ] {
        assert!(
            matches!(candidate(link, None), Some(Candidate::Directory(path)) if path == source)
        );
    }
    for source in [
        "https://example.test/x/vis-extension-release.json?token=redacted",
        "./vis-extension-release.json",
        "https://example.test/tool.json?token=redacted",
        "https://example.test/tool",
        "https://example.test/release.zip",
        "https://example.test/notice.visplugin",
    ] {
        assert!(matches!(candidate(source, None), Some(Candidate::Direct)));
    }
}

#[test]
fn native_archive_detection_checks_its_declaration() {
    let target = Target::host().unwrap();
    let stage = Stage::new(&std::env::temp_dir()).unwrap();
    let zip = archive("");
    let digest = package_fetch::hex(ring::digest::digest(&ring::digest::SHA256, &zip).as_ref());
    let path = stage.0.join("greet.zip");
    fs::write(&path, zip).unwrap();
    let probe = stage.0.join("probe");
    fs::create_dir(&probe).unwrap();
    assert!(matches!(
        candidate(path.to_str().unwrap(), None),
        Some(Candidate::Direct)
    ));
    let review = prepare_candidate(
        path.to_str().unwrap(),
        Options {
            hash: Some(&digest),
            allow_http: false,
        },
        &probe,
        target,
        false,
    )
    .unwrap()
    .unwrap()
    .0;
    assert_eq!(review.name, "greet");
    let probe = stage.0.join("runtime-probe");
    fs::create_dir(&probe).unwrap();
    fs::write(
        &path,
        write::zip(
            &[Entry {
                name: DECLARATION,
                executable: false,
                data: br#"{"implementations":{"example":"extension.py"}}"#,
            }],
            false,
        ),
    )
    .unwrap();
    assert!(
        prepare_candidate(
            path.to_str().unwrap(),
            Options {
                hash: None,
                allow_http: false
            },
            &probe,
            target,
            false
        )
        .unwrap()
        .is_none()
    );
}

#[test]
fn only_an_explicit_native_release_selects_a_release_archive() {
    let target = Target::host().unwrap();
    let zip = archive("");
    let stage = Stage::new(&std::env::temp_dir()).unwrap();
    let index = stage.0.join(ASSET);
    fs::write(&index, manifest(target, &zip).to_string()).unwrap();
    fs::write(stage.0.join("greet.zip"), &zip).unwrap();
    let declaration = stage.0.join(DECLARATION);
    fs::write(
        &declaration,
        include_str!("../../../../../contract/fixtures/extension-native.json"),
    )
    .unwrap();
    assert!(declares_native(&declaration));
    fs::write(
        &declaration,
        r#"{"implementations":{"interpreted":"extension.src"}}"#,
    )
    .unwrap();
    assert!(!declares_native(&declaration));
    for (json, is_index, is_native) in [
        (
            r#"{"packages":null,"protocol":1,"implementations":null}"#,
            true,
            false,
        ),
        (
            r#"{"packages":[],"implementations":{"native":null}}"#,
            false,
            true,
        ),
        (r#"{"implementations":["native"]}"#, false, false),
        ("[1,2,{}]", false, false),
        ("{", false, false),
    ] {
        let kind = Kind::read(json.as_bytes());
        assert_eq!(kind.packages && kind.protocol, is_index, "{json}");
        assert_eq!(kind.implementations.native, is_native, "{json}");
    }
    assert!(candidate("example/greet", None).is_none());
    let options = Options {
        hash: None,
        allow_http: false,
    };
    let work = Stage::new(&std::env::temp_dir()).unwrap();
    let (review, _) = prepare_candidate(index.to_str().unwrap(), options, &work.0, target, true)
        .unwrap()
        .unwrap();
    assert_eq!(
        (review.name.as_str(), review.version.as_str()),
        ("greet", "1.0.0")
    );
}

#[test]
fn direct_plugin_bytes_choose_the_installer_before_native_review() {
    let source = Stage::new(&std::env::temp_dir()).unwrap();
    let target = Target::host().unwrap();
    let stage = Stage::new(&source.0).unwrap();
    let path = source.0.join("payload.json");
    let link = path.to_str().unwrap();
    let mut args = vis_cli::Arguments::default();
    args.give(Name::Trust, None);
    let load = |hash| {
        stage_package(
            Candidate::Direct,
            link,
            &args,
            Options {
                hash,
                allow_http: false,
            },
            &stage.0,
            target,
        )
    };
    let document = b"{\"manifest\":{},\"backend\":\"code\",\"web\":\"document\"}";
    fs::write(&path, document).unwrap();
    assert!(matches!(load(None).unwrap(), Staged::Gateway(bytes) if bytes==document));
    let zip = archive("");
    fs::write(source.0.join("greet.zip"), &zip).unwrap();
    fs::write(&path, manifest(target, &zip).to_string()).unwrap();
    let hash = package_fetch::hex(ring::digest::digest(&ring::digest::SHA256, &zip).as_ref());
    assert!(
        matches!(load(Some(&hash)).unwrap(), Staged::Native(package, false) if package.name=="greet")
    );
}

#[test]
fn compressed_plugin_without_a_pin_stops_before_staging_any_bytes() {
    let source = Stage::new(&std::env::temp_dir()).unwrap();
    let input = source.0.join("download.json");
    let staged = source.0.join("archive");
    let mut args = vis_cli::Arguments::default();
    args.give(Name::Trust, None);
    for signature in [b"PK\x03\x04", b"\x1f\x8b\x08\x00"] {
        fs::write(&input, signature).unwrap();
        let error = package_fetch::direct(input.to_str().unwrap(), &args, &staged)
            .err()
            .expect("an unpinned native archive must stop at the signature");
        assert!(error.to_string().contains("--sha256"));
        assert_eq!(fs::metadata(&staged).unwrap().len(), 0);
    }
}
