//! Find credentials in files and environment variables for snapshot export.
use crate::host::environment;
use serde_json::Value;
use std::{
    fs,
    io::{BufReader, Read},
    path::{Path, PathBuf},
};
pub(super) use vis_gateway_core::snapshot::Redact;
use vis_gateway_core::snapshot::{gather_json, secret_name};

const MAX_INPUT: u64 = 1024 * 1024;

fn read(path: &Path) -> Option<String> {
    if !fs::symlink_metadata(path).ok()?.is_file() {
        return None;
    }
    let file = fs::File::open(path).ok()?;
    if !file.metadata().ok()?.is_file() {
        return None;
    }
    let mut text = String::new();
    BufReader::new(file)
        .take(MAX_INPUT + 1)
        .read_to_string(&mut text)
        .ok()?;
    (text.len() as u64 <= MAX_INPUT).then_some(text)
}

/// Auth files: `*-auth.json` in the home, and account files under `auth/`
/// (`auth/<kind>/<uuid>.json`, a Copilot realm one level deeper).
fn auth_files(home: &Path) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = fs::read_dir(home)
        .into_iter()
        .flatten()
        .flatten()
        .filter(|f| f.file_name().to_string_lossy().ends_with("-auth.json"))
        .map(|f| f.path())
        .collect();
    let mut dirs = vec![(home.join("auth"), 0)];
    while let Some((dir, depth)) = dirs.pop() {
        for entry in fs::read_dir(&dir).into_iter().flatten().flatten() {
            let Ok(kind) = entry.file_type() else {
                continue;
            };
            if kind.is_dir() && depth < 2 {
                dirs.push((entry.path(), depth + 1));
            } else if !kind.is_dir() && entry.file_name().to_string_lossy().ends_with(".json") {
                files.push(entry.path());
            }
        }
    }
    files
}

pub(super) fn new(home: &Path, root: Option<&Path>, token: String) -> Redact {
    let mut found = vec![token];
    if let Some(token) = read(&home.join("gateway.token")) {
        found.push(token.trim().into());
    }
    found.extend(vis_contract::env::all().filter_map(|(name, val)| {
        secret_name(&name.to_string_lossy())
            .then(|| val.into_string().ok())
            .flatten()
    }));
    for file in auth_files(home) {
        if let Some(v) = read(&file).and_then(|s| serde_json::from_str::<Value>(&s).ok()) {
            gather_json(&v, false, &mut found);
        }
    }
    found.extend(environment::kept_secrets());
    let files = root.map(|root| environment::dotenv(root, false));
    let files = files.into_iter().flatten();
    found.extend(
        files
            .filter(|(key, _)| secret_name(key))
            .map(|(_, value)| value),
    );
    Redact::forms(found)
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    #[test]
    fn account_auth_files_are_redacted() {
        let home = std::env::temp_dir().join(format!("vis-redact-auth-{}", std::process::id()));
        let dir = home.join("auth/openai-codex");
        let realm = home.join("auth/github-copilot/realm");
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::create_dir_all(&realm).unwrap();
        std::fs::write(
            dir.join("5f1c0000-0000-4000-8000-000000000000.json"),
            r#"{"access_token":"codex-secret-token-0123456789"}"#,
        )
        .unwrap();
        std::fs::write(
            realm.join("5f1c0000-0000-4000-8000-000000000000.json"),
            r#"{"oauth_token":"copilot-secret-token-0123456789"}"#,
        )
        .unwrap();
        let redact = super::new(&home, None, String::new());
        std::fs::remove_dir_all(&home).unwrap();
        let mut value = json!([
            "codex-secret-token-0123456789",
            "copilot-secret-token-0123456789"
        ]);
        redact.json(&mut value);
        let text = value.to_string();
        assert!(!text.contains("codex-secret"), "{text}");
        assert!(!text.contains("copilot-secret"), "{text}");
    }
}
