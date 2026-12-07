use serde_json::Value;
use sha2::{Digest as _, Sha256};
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::Path;

fn fixture(path: &Path) -> Value {
    let data = fs::read(path).unwrap();
    assert!(data.len() < 1_000_000, "{}", path.display());
    let source = std::str::from_utf8(&data).unwrap();
    let without_examples = (path.file_name().and_then(|name| name.to_str())
        == Some("runtime-manual-search.json"))
    .then(|| {
        // These public examples are in sessions-api.md and reporting-bugs.md.
        source
            .replace("/Users/me/projects/api&quot;})", "")
            .replace("/Users/jane/work/acme/….", "")
    });
    let text = without_examples.as_deref().unwrap_or(source);
    for private in [
        "/Users/",
        "/var/folders/",
        "/private/tmp/vis-golden-",
        "/private/tmp/vg-golden-",
    ] {
        assert!(
            !text.contains(private),
            "{} contains a private path",
            path.display()
        );
    }
    serde_json::from_slice(&data).unwrap()
}

#[test]
fn captures_name_one_recording_commit() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..");
    let dir = root.join("tests/golden");
    if !dir.exists() {
        return;
    }
    let manifest = dir.join("capture-provenance");
    let retained = manifest.is_file().then(|| {
        let manifest: Value = serde_json::from_slice(&fs::read(manifest).unwrap()).unwrap();
        manifest
    });
    // The recording pin is in the provenance manifest. Without it, each capture names one commit.
    let pinned = retained
        .as_ref()
        .and_then(|manifest| manifest["pin"].as_str().map(str::to_owned));
    let mut commits = BTreeSet::new();
    for file in fs::read_dir(dir).unwrap() {
        let path = file.unwrap().path();
        if path.extension().is_some_and(|ext| ext == "json") {
            let doc = fixture(&path);
            let captured = doc["engine"]["commit"].as_str().unwrap();
            if pinned.as_deref().is_some_and(|commit| captured != commit) {
                let manifest = retained.as_ref().unwrap();
                let name = path.file_name().unwrap().to_str().unwrap();
                let digest = Sha256::digest(fs::read(&path).unwrap());
                assert_eq!(manifest["recorded_at"], captured, "{name}");
                assert_eq!(manifest["sha256"][name], format!("{digest:x}"), "{name}");
            } else if pinned.is_none() {
                commits.insert(captured.to_owned());
            }
            assert_eq!(
                doc["engine"]["build"],
                &captured[..12],
                "{}",
                path.display()
            );
        }
    }
    assert!(commits.len() <= 1, "{commits:?}");
}

#[test]
fn fresh_and_populated_sweeps_cover_the_vendored_get_routes() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..");
    let doc: Value =
        serde_json::from_slice(&fs::read(root.join("contract/schema/gateway.json")).unwrap())
            .unwrap();
    let paths: BTreeSet<String> = doc["x-vis-routes"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|r| r["operations"].get("get").is_some())
        .map(|r| r["path"].as_str().unwrap().to_owned())
        .collect();
    let mut modes: BTreeMap<String, BTreeSet<String>> = BTreeMap::new();
    let dir = root.join("tests/golden");
    if !dir.exists() {
        return;
    }
    for file in fs::read_dir(&dir).unwrap() {
        let file = file.unwrap();
        let name = file.file_name();
        let Some((mode, _)) = name
            .to_str()
            .and_then(|s| s.strip_prefix("read-"))
            .and_then(|s| s.split_once('-'))
        else {
            continue;
        };
        let coverage = modes.entry(mode.into()).or_default();
        for exchange in fixture(&file.path())["exchanges"].as_array().unwrap() {
            if let Some(path) = exchange["contract"].as_str() {
                assert_eq!(exchange["request"]["method"], "GET");
                assert!(coverage.insert(path.into()), "{mode} repeats {path}");
            }
        }
    }
    assert_eq!(modes.remove("fresh").unwrap(), paths);
    // The populated set has no success replies for these reads.
    let populated: BTreeSet<String> = paths
        .iter()
        .filter(|path| {
            !path.ends_with("/context") && !path.ends_with("/prompt") && !path.ends_with("/usage")
        })
        .cloned()
        .collect();
    assert_eq!(modes.remove("populated").unwrap(), populated);
    assert!(modes.is_empty());
}

#[test]
fn scripted_turns_have_terminal_events_and_real_python_output() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..");
    let dir = root.join("tests/golden");
    if !dir.exists() {
        return;
    }
    let turns = fixture(&dir.join("turns.json"));
    let replies = turns["exchanges"].as_array().unwrap();
    let create = &replies[0]["response"];
    assert_eq!(create["status"], 201);
    assert_eq!(create["body"]["json"]["resume"]["cursor"], 0);
    assert_eq!(
        create["body"]["json"]["resume"]["workspace"]["root"],
        "<shadow-home>/workspace"
    );
    let frames = replies.iter().flat_map(|x| {
        x["response"]["body"]["sse"]
            .as_array()
            .into_iter()
            .flatten()
    });
    let mut bodies = Vec::new();
    for frame in frames {
        let payload = &frame["data"]["json"];
        if let Some(seq) = payload["seq"].as_u64() {
            assert_eq!(frame["fields"][0], format!("id: {seq}"));
        }
        bodies.push(payload);
    }
    assert!(
        bodies
            .iter()
            .any(|e| e["type"] == "block.output" && e["stdout"] == "42")
    );
    assert_eq!(
        bodies
            .iter()
            .filter(|e| e["type"] == "turn.completed")
            .count(),
        2
    );
    assert!(bodies.iter().any(|e| e["type"] == "turn.cancelled"));
    assert!(bodies.iter().any(|e| e["type"] == "turn.queued.deleted"));
    assert!(
        replies
            .iter()
            .any(|r| r["response"]["body"]["json"]["status"] == "queued")
    );
}
