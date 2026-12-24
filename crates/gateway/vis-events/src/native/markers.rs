//! The files that say which sessions run a turn or wait for the user. Each gateway of a home reads
//! them.

use super::{FLOOR_LOCK, record_lock};
use crate::{Event, Kind, Payload};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::json;
use std::{fs, io, path::Path};
use vis_contract::{event::ViewOpened, foreign, view::InputView};

/// `live/<session>.json`: the turn that runs.
#[derive(Debug, Deserialize, Serialize)]
pub struct LiveMarker {
    schema: u64,
    pub session_id: String,
    #[serde(default, deserialize_with = "foreign::filled")]
    pub turn_id: Option<String>,
    #[serde(default)]
    seq: u64,
    pub pid: i64,
    #[serde(default)]
    started_at: u64,
}

/// `waiting/<session>.json`: the open requests that this session shows.
#[derive(Debug, Deserialize, Serialize)]
pub struct WaitingMarker {
    schema: u64,
    pub session_id: String,
    pub pid: i64,
    pub requests: Vec<Waiting>,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct Waiting {
    id: String,
    since: u64,
    /// The session that asked. Another one can show its request.
    #[serde(default)]
    session_id: Option<String>,
}

fn read<T: DeserializeOwned>(path: &Path) -> Option<T> {
    serde_json::from_slice(&fs::read(path).ok()?).ok()
}

fn write(path: &Path, marker: &impl Serialize) -> io::Result<()> {
    let mut name = path.as_os_str().to_os_string();
    name.push(format!(".{}.tmp", std::process::id()));
    let scratch = std::path::PathBuf::from(name);
    let result =
        fs::write(&scratch, json!(marker).to_string()).and_then(|_| fs::rename(&scratch, path));
    if result.is_err() {
        let _ = fs::remove_file(scratch);
    }
    result
}

fn live(dir: &Path, update: impl FnOnce() -> io::Result<()>) -> io::Result<()> {
    // POSIX record locks are process-wide; also serialize this process's writer.
    let _local = FLOOR_LOCK
        .lock()
        .map_err(|_| io::Error::other("Journal lock unavailable"))?;
    fs::create_dir_all(dir)?;
    let lock = fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(dir.join("markers.lock"))?;
    record_lock(&lock)?;
    update()
}

fn remove(path: &Path) -> io::Result<()> {
    match fs::remove_file(path) {
        Err(err) if err.kind() == io::ErrorKind::NotFound => Ok(()),
        result => result,
    }
}

fn remove_waiting(gateway: &Path, path: &Path, keep: impl Fn(&Waiting) -> bool) {
    let _ = live(&gateway.join("live"), || {
        if let Some(mut marker) = read::<WaitingMarker>(path) {
            let before = marker.requests.len();
            marker.requests.retain(keep);
            if marker.requests.is_empty() {
                remove(path)?;
            } else if marker.requests.len() != before {
                write(path, &marker)?;
            }
        }
        Ok(())
    });
}

fn clear_raised(gateway: &Path, sid: &str) {
    if let Ok(files) = fs::read_dir(gateway.join("waiting")) {
        for file in files.flatten() {
            let path = file.path();
            if path.extension().and_then(|v| v.to_str()) != Some("json") {
                continue;
            }
            let shown = path
                .file_stem()
                .and_then(|v| v.to_str())
                .unwrap_or_default();
            remove_waiting(gateway, &path, |request| {
                request.session_id.as_deref().unwrap_or(shown) != sid
            });
        }
    }
}

pub(super) fn update(
    gateway: &Path,
    event: &Event,
    pid: i64,
    written: bool,
    producer_alive: fn(i64) -> bool,
) {
    match event.kind() {
        Some(Kind::TurnStarted) if written => started(gateway, event, pid),
        Some(Kind::ViewOpen) if written => {
            if let Some(Payload::ViewOpen(ViewOpened::Input { view, .. })) = event.payload() {
                asked(gateway, event, pid, view);
            }
        }
        Some(Kind::ViewClose) if written => {
            let file = gateway
                .join("waiting")
                .join(format!("{}.json", event.sid()));
            let subject = event.subject();
            if let Some(id) = subject.view_id {
                remove_waiting(gateway, &file, |request| request.id != id);
            }
        }
        Some(kind) if kind.is_terminal() => ended(gateway, event, pid, producer_alive),
        _ => (),
    }
}

fn started(gateway: &Path, event: &Event, pid: i64) {
    let Some(turn_id) = event.turn_id() else {
        return;
    };
    let marker = LiveMarker {
        schema: 1,
        session_id: event.sid().to_owned(),
        turn_id: Some(turn_id.into_owned()),
        seq: event.seq(),
        pid,
        started_at: event.ts(),
    };
    let dir = gateway.join("live");
    let _ = live(&dir, || {
        write(&dir.join(format!("{}.json", event.sid())), &marker)
    });
}

fn ended(gateway: &Path, event: &Event, pid: i64, producer_alive: fn(i64) -> bool) {
    let dir = gateway.join("live");
    let file = dir.join(format!("{}.json", event.sid()));
    let mut cleared = false;
    let _ = live(&dir, || {
        let is_over = read::<LiveMarker>(&file).is_none_or(|marker| {
            let is_ours = marker.pid == pid;
            marker.turn_id.as_deref() == event.turn_id().as_deref()
                && if is_ours {
                    marker.seq <= event.seq()
                } else {
                    !producer_alive(marker.pid)
                }
        });
        if is_over {
            remove(&file)?;
            cleared = true;
        }
        Ok(())
    });
    if cleared {
        clear_raised(gateway, event.sid());
    }
}

fn asked(gateway: &Path, event: &Event, pid: i64, view: InputView) {
    let dir = gateway.join("waiting");
    let file = dir.join(format!("{}.json", event.sid()));
    let asker = view.session_id.map(|id| id.as_str().to_owned());
    let _ = live(&gateway.join("live"), || {
        fs::create_dir_all(&dir)?;
        let mut requests = read::<WaitingMarker>(&file)
            .filter(|marker| marker.pid == pid)
            .map(|marker| marker.requests)
            .unwrap_or_default();
        requests.retain(|request| request.id != view.id);
        requests.push(Waiting {
            id: view.id.clone(),
            since: event.ts(),
            session_id: Some(asker.unwrap_or_else(|| event.sid().to_owned())),
        });
        let marker = WaitingMarker {
            schema: 1,
            session_id: event.sid().to_owned(),
            pid,
            requests,
        };
        write(&file, &marker)
    });
}

pub(super) fn forget(gateway: &Path, sid: &str) {
    let live_dir = gateway.join("live");
    let name = format!("{sid}.json");
    let _ = live(&live_dir, || {
        remove(&live_dir.join(&name))?;
        remove(&gateway.join("waiting").join(&name))
    });
    clear_raised(gateway, sid);
}
