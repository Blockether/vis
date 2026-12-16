use std::{
    fs,
    path::{Path, PathBuf},
};

use serde_json::{Value, json};
use vis_codec::etag::sha256_hex;
use vis_gateway_core::{Gateway, store::SessionFacts};

use super::ResultSet;

const MAX_SAVED: usize = 1024 * 1024;
const READ_LIMIT: u64 = 1024 * 1024 + 1;

pub(super) struct Paths {
    checks: PathBuf,
    ai: PathBuf,
}

impl Paths {
    pub(super) fn new(gateway: &Gateway, facts: &SessionFacts, request: &Value) -> Self {
        let key = json!([
            facts.session.id,
            facts.root,
            request["scope"].as_str().unwrap_or("session"),
            request["merged"].as_bool().unwrap_or(false),
            request["checkpoint"],
            request["path"],
        ]);
        let key = sha256_hex(key.to_string().as_bytes());
        let folder = PathBuf::from(&gateway.services().configuration.paths.home)
            .join("review")
            .join("analysis")
            .join(key);
        Self {
            checks: folder.join("checks.json"),
            ai: folder.join("ai.json"),
        }
    }

    pub(super) async fn load(&self) -> (Option<ResultSet>, Option<ResultSet>) {
        let (checks, ai) = (self.checks.clone(), self.ai.clone());
        crate::host::spawn_blocking(move || (read(&checks), read(&ai)))
            .await
            .unwrap_or_default()
    }

    pub(super) async fn save(&self, ai: bool, result: &ResultSet) -> bool {
        let path = if ai { &self.ai } else { &self.checks }.clone();
        let Ok(bytes) = serde_json::to_vec(result) else {
            return false;
        };
        if bytes.len() > MAX_SAVED {
            return false;
        }
        crate::host::spawn_blocking(move || write(&path, &bytes))
            .await
            .is_ok_and(|result| result.is_ok())
    }
}

fn read(path: &Path) -> Option<ResultSet> {
    use std::io::Read;
    let mut bytes = Vec::new();
    fs::File::open(path)
        .ok()?
        .take(READ_LIMIT)
        .read_to_end(&mut bytes)
        .ok()?;
    if bytes.len() > MAX_SAVED {
        return None;
    }
    serde_json::from_slice(&bytes).ok()
}

fn write(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::io::{Error, Write};
    let folder = path
        .parent()
        .ok_or_else(|| Error::other("Missing review state folder"))?;
    fs::create_dir_all(folder)?;
    let mut suffix = [0; 16];
    getrandom::fill(&mut suffix).map_err(|_| Error::other("Cannot name review state file"))?;
    let temp = folder.join(format!("{:032x}.tmp", u128::from_le_bytes(suffix)));
    let mut options = fs::OpenOptions::new();
    options.create_new(true).write(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options.open(&temp)?;
    let result = file.write_all(bytes);
    drop(file);
    let result = result.and_then(|()| fs::rename(&temp, path));
    if result.is_err() {
        drop(fs::remove_file(temp));
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::server::NativeRandom;
    use vis_gateway_core::ports::Random;

    #[test]
    fn state_round_trips_replaces_and_discards_invalid_data() {
        let folder = std::env::temp_dir().join(format!(
            "vis-review-analysis-{}",
            NativeRandom.uuid().unwrap()
        ));
        let path = folder.join("checks.json");
        let result = ResultSet {
            revision: "first".into(),
            ..ResultSet::default()
        };
        write(&path, &serde_json::to_vec(&result).unwrap()).unwrap();
        assert_eq!(read(&path).unwrap().revision, "first");
        let second = ResultSet {
            revision: "second".into(),
            ..result
        };
        write(&path, &serde_json::to_vec(&second).unwrap()).unwrap();
        assert_eq!(read(&path).unwrap().revision, "second");
        assert_eq!(fs::read_dir(&folder).unwrap().count(), 1);
        write(&path, b"not JSON").unwrap();
        assert!(read(&path).is_none());
        fs::remove_dir_all(&folder).unwrap();
    }
}
