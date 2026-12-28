use serde_json::Value;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};
use vis_schema::{Registry, validate_with_registry};

fn files(root: &Path) -> Vec<PathBuf> {
    let mut paths = Vec::new();
    for child in fs::read_dir(root).unwrap() {
        let path = child.unwrap().path();
        if path.is_dir() {
            paths.extend(files(&path));
        } else if path.extension().is_some_and(|s| s == "json") {
            paths.push(path);
        }
    }
    paths.sort();
    paths
}

fn read(path: &Path) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}

#[test]
#[ignore = "needs the JSON Schema Test Suite checkout; see docs/SCHEMA.md"]
fn draft_2020_12() {
    let suite = PathBuf::from(std::env::var_os("VIS_SCHEMA_SUITE").expect("set VIS_SCHEMA_SUITE"));
    let tests = suite.join("tests/draft2020-12");
    let remotes = suite.join("remotes");
    let documents: Vec<_> = files(&remotes)
        .into_iter()
        .map(|path| {
            (
                format!(
                    "http://localhost:1234/{}",
                    path.strip_prefix(&remotes).unwrap().display()
                ),
                read(&path),
            )
        })
        .collect();
    let registry: Vec<_> = documents.iter().map(|(uri, v)| (uri.as_str(), v)).collect();
    let registry = Registry::new(&registry).unwrap();
    let mut allowed: BTreeMap<_, _> = include_str!("suite-allowlist.tsv")
        .lines()
        .filter(|s| !s.is_empty() && !s.starts_with('#'))
        .map(|line| {
            let (id, reason) = line.rsplit_once('\t').expect("case and reason");
            assert!(!reason.is_empty());
            (id, reason)
        })
        .collect();
    let mut failed = Vec::new();
    let (mut passed, mut allowed_count) = (0, 0);
    for path in files(&tests) {
        let file = path.strip_prefix(&tests).unwrap().to_str().unwrap();
        let groups = read(&path);
        for group in groups.as_array().unwrap() {
            for case in group["tests"].as_array().unwrap() {
                let expected = case["valid"].as_bool().unwrap();
                let id = format!(
                    "{} | {} | {}",
                    file,
                    group["description"].as_str().unwrap(),
                    case["description"].as_str().unwrap()
                );
                let got = validate_with_registry(
                    &group["schema"],
                    &case["data"],
                    &registry,
                    file.starts_with("optional/format/"),
                );
                if got.is_ok() == expected {
                    passed += 1;
                } else if allowed.remove(id.as_str()).is_some() {
                    allowed_count += 1;
                } else {
                    eprintln!("FAIL {id} | expected {expected} | {got:?}");
                    failed.push(id);
                }
            }
        }
    }
    eprintln!(
        "draft 2020-12: {passed} pass, {allowed_count} allowlisted, {} unexpected",
        failed.len()
    );
    assert_eq!(
        passed + allowed_count + failed.len(),
        2311,
        "use the pinned test suite"
    );
    assert!(allowed.is_empty(), "stale allowlist entries: {allowed:?}");
    assert!(failed.is_empty(), "{} unexpected cases", failed.len());
}
