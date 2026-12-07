use super::{FLOOR_LOCK, record_lock};
use serde_json::{Value, json};
use std::{fs, io, path::Path};
use vis_events::{Event, Kind};

fn read(path: &Path) -> Option<Value> {
    serde_json::from_slice(&fs::read(path).ok()?).ok()
}

fn write(path: &Path, value: &Value) -> io::Result<()> {
    let mut name = path.as_os_str().to_os_string();
    name.push(format!(".{}.tmp", std::process::id()));
    let scratch = std::path::PathBuf::from(name);
    let result = fs::write(&scratch, value.to_string()).and_then(|_| fs::rename(&scratch, path));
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

fn remove_waiting(gateway: &Path, path: &Path, keep: impl Fn(&Value) -> bool) {
    let _ = live(&gateway.join("live"), || {
        if let Some(mut marker) = read(path)
            && let Some(requests) = marker["requests"].as_array_mut()
        {
            let before = requests.len();
            requests.retain(keep);
            if requests.is_empty() {
                remove(path)?;
            } else if requests.len() != before {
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
                request["session_id"].as_str().unwrap_or(shown) != sid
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
    let sid = event.sid();
    let frame = event.as_wire();
    let name = format!("{sid}.json");
    let live_dir = gateway.join("live");
    let file = live_dir.join(&name);
    let waiting_dir = gateway.join("waiting");
    let waiting_file = waiting_dir.join(name);
    match event.kind() {
        Some(Kind::TurnStarted) if written && frame["turn_id"].is_string() => {
            let marker = json!({"schema":1, "session_id":sid, "turn_id":frame["turn_id"],
                "seq":event.seq(), "pid":pid, "started_at":frame["ts"]});
            let _ = live(&live_dir, || write(&file, &marker));
        }
        Some(kind) if kind.is_terminal() => {
            let mut cleared = false;
            let _ = live(&live_dir, || {
                let eligible = read(&file).is_none_or(|marker| {
                    marker["turn_id"] == frame["turn_id"]
                        && match marker["pid"].as_i64() {
                            Some(owner) if owner == pid => {
                                marker["seq"].as_u64().unwrap_or_default() <= event.seq()
                            }
                            Some(owner) => !producer_alive(owner),
                            None => false,
                        }
                });
                if eligible {
                    remove(&file)?;
                    cleared = true;
                }
                Ok(())
            });
            if cleared {
                clear_raised(gateway, sid);
            }
        }
        Some(Kind::ViewOpen) if written && frame["kind"] == "input" => {
            let view = &frame["view"];
            let Some(id) = view["id"].as_str() else {
                return;
            };
            let _ = live(&live_dir, || {
                fs::create_dir_all(&waiting_dir)?;
                let mut requests = read(&waiting_file)
                    .filter(|m| m["pid"].as_i64() == Some(pid))
                    .and_then(|m| m["requests"].as_array().cloned())
                    .unwrap_or_default();
                requests.retain(|request| request["id"] != id);
                requests.push(json!({"id":id, "since":frame["ts"], "session_id":view["session_id"].as_str().unwrap_or(sid)}));
                write(
                    &waiting_file,
                    &json!({"schema":1, "session_id":sid, "pid":pid, "requests":requests}),
                )
            });
        }
        Some(Kind::ViewClose) if written && frame["kind"] == "input" => {
            remove_waiting(gateway, &waiting_file, |request| {
                request["id"] != frame["view_id"]
            });
        }
        _ => (),
    }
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
