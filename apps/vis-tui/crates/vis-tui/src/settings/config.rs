//! Process-local TUI preferences. Gateway values never enter this file.

use serde_json::{Map, Value};
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    sync::{
        Mutex,
        atomic::{AtomicU64, Ordering},
    },
};

pub type Preferences = Map<String, Value>;

const GATEWAY_MIRROR: &str = "toggles";
static LOCK: Mutex<()> = Mutex::new(());
static NEXT_FILE: AtomicU64 = AtomicU64::new(0);

pub fn defaults() -> Preferences {
    serde_json::json!({"theme_name":"auto"})
        .as_object()
        .cloned()
        .unwrap_or_default()
}

pub fn file_path(vis_home: &Path) -> PathBuf {
    vis_home.join("tui").join("config.json")
}

fn read(path: &Path) -> Preferences {
    // Do not block on a FIFO or device. Load regular files only.
    if !path.is_file() {
        return Preferences::new();
    }
    fs::read(path)
        .ok()
        .and_then(|bytes| serde_json::from_slice(&bytes).ok())
        .unwrap_or_default()
}

fn write(path: &Path, prefs: &Preferences) -> io::Result<()> {
    let parent = path.parent().expect("Config has a parent");
    fs::create_dir_all(parent)?;
    let (temp, mut file) = loop {
        let n = NEXT_FILE.fetch_add(1, Ordering::Relaxed);
        let temp = parent.join(format!(".config-{}-{n}.json", std::process::id()));
        match fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&temp)
        {
            Ok(file) => break (temp, file),
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists => (),
            Err(e) => return Err(e),
        }
    };
    let result = (|| {
        serde_json::to_writer_pretty(&mut file, prefs)?;
        file.write_all(b"\n")?;
        drop(file);
        fs::rename(&temp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(temp);
    }
    result
}

pub fn load_raw(vis_home: &Path) -> Preferences {
    let _guard = LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    read(&file_path(vis_home))
}

pub fn update(vis_home: &Path, change: impl FnOnce(&mut Preferences)) -> io::Result<Preferences> {
    let _guard = LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let path = file_path(vis_home);
    let mut prefs = read(&path);
    prefs.remove(GATEWAY_MIRROR);
    change(&mut prefs);
    prefs.remove(GATEWAY_MIRROR);
    write(&path, &prefs)?;
    Ok(prefs)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn keeps_local_preferences_and_drops_the_gateway_mirror() {
        let home = std::env::temp_dir().join(format!(
            "vis-settings-{}-{}",
            std::process::id(),
            NEXT_FILE.fetch_add(1, Ordering::Relaxed)
        ));
        let path = file_path(&home);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        assert!(load_raw(&home).is_empty());
        fs::write(&path, b"[]").unwrap();
        assert!(load_raw(&home).is_empty());
        fs::write(
            &path,
            br#"{"toggles":{"sample":false},"theme_name":"vis-light"}"#,
        )
        .unwrap();
        assert_eq!(load_raw(&home)["theme_name"], "vis-light");
        let next = update(&home, |prefs| {
            assert!(!prefs.contains_key(GATEWAY_MIRROR));
            prefs.insert("theme_name".into(), json!("vis-dark"));
            prefs.insert(GATEWAY_MIRROR.into(), json!({"sample":true}));
        })
        .unwrap();
        assert_eq!(
            next,
            json!({"theme_name":"vis-dark"})
                .as_object()
                .unwrap()
                .clone()
        );
        fs::remove_dir_all(home).unwrap();
    }
}
