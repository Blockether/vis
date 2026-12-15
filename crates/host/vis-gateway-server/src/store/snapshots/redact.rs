//! Find credentials in files and environment variables for snapshot export.
use serde_json::Value;
use std::{
    fs,
    io::{BufReader, Read},
    path::Path,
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

pub(super) fn new(home: &Path, root: Option<&Path>, token: String) -> Redact {
    let mut found = vec![token];
    if let Some(token) = read(&home.join("gateway.token")) {
        found.push(token.trim().into());
    }
    found.extend(std::env::vars_os().filter_map(|(name, val)| {
        secret_name(&name.to_string_lossy())
            .then(|| val.into_string().ok())
            .flatten()
    }));
    if let Ok(files) = fs::read_dir(home) {
        for file in files
            .flatten()
            .filter(|f| f.file_name().to_string_lossy().ends_with("-auth.json"))
        {
            if let Some(v) = read(&file.path()).and_then(|s| serde_json::from_str::<Value>(&s).ok())
            {
                gather_json(&v, false, &mut found);
            }
        }
    }
    if let Some(env) = root.and_then(|root| read(&root.join(".env"))) {
        for line in env.lines() {
            let line = line.trim().strip_prefix("export ").unwrap_or(line.trim());
            if let Some((key, value)) = line.split_once('=')
                && secret_name(key)
            {
                let value = value.trim();
                let value = value
                    .strip_prefix(['\'', '"'])
                    .and_then(|s| s.strip_suffix(['\'', '"']))
                    .unwrap_or(value);
                found.push(value.into());
            }
        }
    }
    Redact::forms(found)
}
