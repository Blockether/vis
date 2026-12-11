//! Store one review per loose source and runtime. A pending review grants nothing.

use super::approval;
#[cfg(windows)]
use crate::compat::fs::DirBuilderExt;
use crate::discovery;
use crate::server::Canonical;
use serde_json::{Value, json};
#[cfg(unix)]
use std::os::unix::fs::DirBuilderExt;
use std::{
    collections::BTreeSet,
    fs::{self, DirBuilder},
    io::{self, Read},
    path::{Path, PathBuf},
    sync::Mutex,
};
use vis_codec::{etag::sha256_hex, wire::ordered_json_str};
use vis_guest::runtime::DISCOVER_BYTES;

const MAX_REQUESTS: usize = 256;
const MAX_RECORD: u64 = 512 * 1024;
// POSIX locks coordinate processes. They do not serialize threads in one process.
static WRITER: Mutex<()> = Mutex::new(());

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Identity {
    pub path: PathBuf,
    pub source_digest: String,
    pub runtime_id: String,
    pub runtime_digest: String,
    pub python_abi: Option<String>,
    pub bb_version: Option<String>,
    pub extension: String,
}

type Request = (String, String);

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Review {
    pub identity: Identity,
    pub requests: BTreeSet<Request>,
    pub id: String,
    pub approval: Option<Value>,
}

fn refuse(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, message)
}

fn digest(value: Value) -> String {
    sha256_hex(ordered_json_str(&value).as_bytes())
}

pub(super) mod cli;
pub(crate) mod worker;

impl Identity {
    fn json(&self) -> Value {
        let mut row = json!({"path":self.path, "source_digest":self.source_digest,
            "runtime_id":self.runtime_id, "runtime_digest":self.runtime_digest, "extension":self.extension});
        for (key, value) in [
            ("python_abi", &self.python_abi),
            ("bb_version", &self.bb_version),
        ] {
            if let Some(value) = value
                && let Some(fields) = row.as_object_mut()
            {
                fields.insert(key.into(), json!(value));
            }
        }
        row
    }

    fn parse(value: &Value) -> Option<Self> {
        Some(Self {
            path: value["path"].as_str()?.into(),
            source_digest: value["source_digest"].as_str()?.into(),
            runtime_id: value["runtime_id"].as_str()?.into(),
            runtime_digest: value["runtime_digest"].as_str()?.into(),
            python_abi: value
                .get("python_abi")
                .and_then(Value::as_str)
                .map(str::to_owned),
            bb_version: value
                .get("bb_version")
                .and_then(Value::as_str)
                .map(str::to_owned),
            extension: value["extension"].as_str()?.into(),
        })
    }

    fn file(&self, directory: &Path) -> PathBuf {
        let key = digest(json!({"path":self.path, "runtime_id":self.runtime_id}));
        directory.join(format!("loose-{key}.json"))
    }

    pub fn source_current(&self) -> bool {
        self.path.canonical().is_ok_and(|path| path == self.path)
            && (|| {
                let mut bytes = vec![];
                approval::open_regular(&self.path)?
                    .take((DISCOVER_BYTES + 1) as u64)
                    .read_to_end(&mut bytes)?;
                Ok::<_, io::Error>(
                    bytes.len() <= DISCOVER_BYTES && sha256_hex(&bytes) == self.source_digest,
                )
            })()
            .unwrap_or(false)
    }

    pub fn checked(&self, user: &Path, home: &Path, kind: &str, name: &str) -> io::Result<Request> {
        let valid = !name.is_empty()
            && name.chars().count() <= 1024
            && !name.chars().any(|c| c.is_ascii_control())
            && match kind {
                "exec" => program_name(name),
                "env" => env_name(name),
                "network" | "proxy" => endpoint(name),
                "write" => self.write_path(user, home, name).is_ok(),
                _ => false,
            };
        if !valid {
            return Err(refuse("Invalid loose extension access request."));
        }
        Ok((kind.into(), name.into()))
    }

    pub fn write_path(&self, user: &Path, home: &Path, name: &str) -> io::Result<PathBuf> {
        let path = Path::new(name);
        let directory = self
            .path
            .parent()
            .ok_or_else(|| refuse("Use a loose extension directory."))?;
        let canonical = path.canonical()?;
        if canonical.as_os_str() != path.as_os_str()
            || path.starts_with(home)
            || path.starts_with(directory)
            || directory.starts_with(path)
            || !vis_policy::extension_grant_permitted(path, user, home)
            || !(path.is_file() || path.is_dir())
        {
            return Err(refuse(
                "Use an existing, canonical path outside the source directory and Vis home.",
            ));
        }
        Ok(canonical)
    }

    pub fn receipt(&self, home: &Path) -> Option<Review> {
        let dir = home.join("extension-approvals");
        approval::real_dir(&dir).ok()?;
        read(&self.file(&dir)).filter(|row| row.identity == *self)
    }

    pub fn record(
        &self,
        home: &Path,
        requests: impl IntoIterator<Item = Request>,
    ) -> io::Result<Review> {
        self.extend(home, requests, false)
    }

    fn record_from_worker(&self, home: &Path, request: Request) -> io::Result<Review> {
        self.extend(home, [request], true)
    }

    fn extend(
        &self,
        home: &Path,
        requests: impl IntoIterator<Item = Request>,
        bound: bool,
    ) -> io::Result<Review> {
        self.update(home, |prior| {
            if (bound && prior.is_none()) || !self.source_current() {
                return Err(refuse(
                    "The loose extension changed. Reload it before requesting access.",
                ));
            }
            let mut rows = prior
                .as_ref()
                .map(|row| row.requests.clone())
                .unwrap_or_default();
            rows.extend(requests);
            if rows.len() > MAX_REQUESTS {
                return Err(refuse(
                    "The loose extension access request limit was reached.",
                ));
            }
            let id = self.review_id(&rows);
            let approval = prior
                .filter(|row| row.id == id)
                .and_then(|row| row.approval);
            Ok(Review {
                id,
                identity: self.clone(),
                requests: rows,
                approval,
            })
        })
    }

    fn review_id(&self, requests: &BTreeSet<Request>) -> String {
        digest(json!([self.json(), requests]))
    }

    fn update(
        &self,
        home: &Path,
        operation: impl FnOnce(Option<Review>) -> io::Result<Review>,
    ) -> io::Result<Review> {
        let _threads = WRITER
            .lock()
            .map_err(|_| io::Error::other("The loose review store is not available."))?;
        let directory = home.join("extension-approvals");
        match DirBuilder::new().mode(0o700).create(&directory) {
            Ok(()) => (),
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists => (),
            Err(e) => return Err(e),
        }
        approval::real_dir(&directory)?;
        let lock = directory.join(".loose.lock");
        if fs::symlink_metadata(&lock).is_ok_and(|file| !file.is_file()) {
            return Err(refuse("Use a regular extension approval lock file."));
        }
        let _processes = discovery::lock(&lock)?;
        let file = self.file(&directory);
        let prior = read(&file).filter(|row| row.identity == *self);
        let next = operation(prior.clone())?;
        if prior.as_ref() != Some(&next) {
            let data = serde_json::to_vec(&next.json())?;
            if data.len() as u64 > MAX_RECORD {
                return Err(refuse("The loose extension review is too large."));
            }
            discovery::write_atomic(&file, &data)?;
        }
        Ok(next)
    }
}

fn read(file: &Path) -> Option<Review> {
    let mut value = approval::document(file, MAX_RECORD).ok()?;
    let row = Review {
        identity: Identity::parse(&value["identity"])?,
        requests: serde_json::from_value(value["requests"].take()).ok()?,
        id: value["id"].as_str()?.into(),
        approval: value.get_mut("approval").map(Value::take),
    };
    (row.requests.len() <= MAX_REQUESTS && row.identity.review_id(&row.requests) == row.id)
        .then_some(row)
}

pub(super) fn reviews(home: &Path) -> io::Result<Vec<Review>> {
    let directory = home.join("extension-approvals");
    match approval::real_dir(&directory) {
        Ok(()) => (),
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(vec![]),
        Err(e) => return Err(e),
    }
    let mut rows = vec![];
    for entry in directory.read_dir()? {
        let file = entry?.path();
        if file
            .file_name()
            .and_then(|name| name.to_str())
            .is_some_and(|name| name.starts_with("loose-") && name.ends_with(".json"))
            && let Some(row) = read(&file)
            && file == row.identity.file(&directory)
        {
            rows.push(row);
        }
    }
    rows.sort_unstable_by(|a, b| {
        (&a.identity.extension, &a.identity.path).cmp(&(&b.identity.extension, &b.identity.path))
    });
    Ok(rows)
}

impl Review {
    fn json(&self) -> Value {
        let mut row =
            json!({"identity":self.identity.json(), "requests":self.requests, "id":self.id});
        if let Some(approval) = &self.approval {
            row["approval"] = approval.clone();
        }
        row
    }

    pub fn pending(&self) -> bool {
        !self.requests.is_empty() && self.approval.is_none()
    }

    fn executables(&self) -> io::Result<std::collections::BTreeMap<&str, &str>> {
        self.requests
            .iter()
            .filter(|(kind, _)| kind == "exec")
            .map(|(_, name)| {
                if !program_name(name) {
                    return Err(refuse("Invalid loose extension executable."));
                }
                Ok((name.as_str(), "Loose extension access."))
            })
            .collect()
    }

    pub fn approve(
        &self,
        home: &Path,
        direct: bool,
        runtime_current: impl FnOnce() -> bool,
    ) -> io::Result<Self> {
        self.identity.update(home, |row| {
            let mut row = row.filter(|row| row.id == self.id && row.pending() && self.identity.source_current() && runtime_current())
                .ok_or_else(|| refuse("The review changed. Reload the extension and list its requests again."))?;
            let network = row.requests.iter().any(|(kind,_)| kind == "network");
            if network != direct {
                return Err(refuse(if network {
                    "Review direct network to all hosts and pass --direct-network. No access changed."
                } else {
                    "This review does not request direct network. Omit --direct-network."
                }));
            }
            let executables = approval::review_programs(row.executables()?)?;
            let user = std::env::var("USER").unwrap_or_else(|_| "operator".into());
            let mut receipt = json!({"approved_by":user,"direct_network":network});
            if !executables.is_empty() {
                receipt["executables"] = json!(executables);
            }
            row.approval = Some(receipt);
            Ok(row)
        })
    }
}

pub(super) fn program_name(name: &str) -> bool {
    name.len() <= 128
        && name
            .bytes()
            .next()
            .is_some_and(|b| b.is_ascii_alphanumeric() || b == b'_')
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"_.+-".contains(&b))
}

fn env_name(name: &str) -> bool {
    let key = name.to_ascii_uppercase();
    !key.starts_with("VIS_")
        && !vis_guest::native::blocked_env(key.as_bytes())
        && !matches!(
            key.as_str(),
            "PATH"
                | "HOME"
                | "USER"
                | "SHELL"
                | "TMPDIR"
                | "PWD"
                | "HTTP_PROXY"
                | "HTTPS_PROXY"
                | "ALL_PROXY"
                | "NO_PROXY"
        )
        && name.len() <= 128
        && name
            .bytes()
            .next()
            .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

fn endpoint(name: &str) -> bool {
    let Some((host, port)) = name.rsplit_once(':') else {
        return false;
    };
    if !(1..=5).contains(&port.len())
        || !port.bytes().all(|b| b.is_ascii_digit())
        || !port.parse::<u16>().is_ok_and(|port| port > 0)
    {
        return false;
    }
    if let Some(ip) = host
        .strip_prefix('[')
        .and_then(|host| host.strip_suffix(']'))
    {
        return (2..=45).contains(&ip.len())
            && ip.bytes().all(|b| b"0123456789abcdef:.".contains(&b));
    }
    let alnum = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit();
    host.len() <= 253
        && host.bytes().next().is_some_and(alnum)
        && host.bytes().all(|b| alnum(b) || matches!(b, b'.' | b'-'))
}

#[cfg(test)]
mod tests;
