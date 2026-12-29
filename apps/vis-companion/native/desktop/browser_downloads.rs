//! Browser downloads never open automatically. The owner can ask Finder to show a file by ID.
use super::{Page, allowed};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::atomic::{AtomicU32, Ordering},
    time::{SystemTime, UNIX_EPOCH},
};
use tauri::{Manager, Url, Webview, ipc::Channel, webview::DownloadEvent};
use tauri_plugin_opener::OpenerExt;

const MISSING: &str = "This download is no longer available.";
const UNAVAILABLE: &str = "Could not access Downloads/Vis Browser.";

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Download {
    id: String,
    name: String,
    bytes: u64,
    modified_at: u64,
}

fn root(downloads: &Path) -> Result<PathBuf, String> {
    let path = downloads.join("Vis Browser");
    if !path.is_absolute() {
        return Err(UNAVAILABLE.into());
    }
    fs::create_dir_all(&path).map_err(|_| UNAVAILABLE)?;
    if !path.symlink_metadata().is_ok_and(|info| info.is_dir()) {
        return Err(UNAVAILABLE.into());
    }
    Ok(path)
}

pub(super) fn folder(view: &Webview) -> Result<PathBuf, String> {
    root(&view.path().download_dir().map_err(|_| UNAVAILABLE)?)
}

// Each request gets an exclusive directory, including simultaneous downloads
// of the same name. The ID never encodes the URL or any part of the filename.
fn directory_id() -> String {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let time = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_nanos();
    format!(
        "{time:016x}{:08x}{:08x}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    )
}

fn plain(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 255
        && !name.starts_with('.')
        && name.trim() == name
        && !name.chars().any(|c| {
            c.is_control()
                || "\\/:*?\"<>|".contains(c)
                || matches!(c, '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}')
        })
}

fn destination(folder: &Path, name: &str) -> Result<PathBuf, String> {
    if !plain(name) {
        return Err("Invalid download name.".into());
    }
    let directory = folder.join(directory_id());
    fs::create_dir(&directory).map_err(|_| UNAVAILABLE)?;
    Ok(directory.join(name))
}

fn resolve(folder: &Path, id: &str) -> Result<PathBuf, String> {
    if id.len() != 32 || !id.bytes().all(|c| c.is_ascii_hexdigit()) {
        return Err(MISSING.into());
    }
    let directory = folder.join(id);
    if !directory.symlink_metadata().is_ok_and(|info| info.is_dir()) {
        return Err(MISSING.into());
    }
    let mut files = fs::read_dir(directory)
        .map_err(|_| MISSING)?
        .flatten()
        .filter(|file| file.file_type().is_ok_and(|kind| kind.is_file()))
        .filter(|file| file.file_name().to_str().is_some_and(plain));
    let file = files.next().ok_or(MISSING)?;
    if files.next().is_some() {
        return Err(MISSING.into());
    }
    Ok(file.path())
}

fn describe(path: &Path) -> Result<Download, String> {
    let name = path.file_name().and_then(|s| s.to_str()).ok_or(MISSING)?;
    let id = path
        .parent()
        .and_then(Path::file_name)
        .and_then(|s| s.to_str())
        .ok_or(MISSING)?;
    let info = path.symlink_metadata().map_err(|_| MISSING)?;
    if !info.is_file() {
        return Err(MISSING.into());
    }
    let modified = info
        .modified()
        .map_err(|_| MISSING)?
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default();
    Ok(Download {
        id: id.into(),
        name: name.into(),
        bytes: info.len(),
        modified_at: modified.as_millis() as u64,
    })
}

pub(super) fn list(folder: &Path) -> Result<Vec<Download>, String> {
    let mut rows = Vec::new();
    for entry in fs::read_dir(folder).map_err(|_| UNAVAILABLE)?.flatten() {
        let name = entry.file_name();
        let Some(id) = name.to_str() else { continue };
        if let Ok(row) = resolve(folder, id).and_then(|path| describe(&path)) {
            rows.push(row);
        }
    }
    rows.sort_unstable_by(|a, b| {
        b.modified_at
            .cmp(&a.modified_at)
            .then_with(|| b.id.cmp(&a.id))
    });
    rows.truncate(100);
    Ok(rows)
}

pub(super) fn reveal(view: &Webview, id: &str) -> Result<(), String> {
    let file = resolve(&folder(view)?, id)?;
    view.opener()
        .reveal_item_in_dir(file)
        .map_err(|_| MISSING.to_owned())
}

pub(super) fn open(view: &Webview) -> Result<(), String> {
    let folder = folder(view)?;
    view.opener()
        .open_path(folder.to_str().ok_or(UNAVAILABLE)?, None::<&str>)
        .map_err(|_| UNAVAILABLE.to_owned())
}

#[cfg(any(test, target_os = "macos"))]
pub(super) fn save(folder: &Path, name: &str, data: &[u8]) -> Result<Download, String> {
    use std::io::Write;
    let path = destination(folder, name)?;
    let mut file = fs::File::create_new(&path).map_err(|_| UNAVAILABLE)?;
    if file.write_all(data).is_err() {
        drop(file);
        let _ = fs::remove_file(&path);
        return Err("Could not save this screenshot.".into());
    }
    drop(file);
    describe(&path)
}

fn allowed_download(url: &Url) -> bool {
    allowed(url)
        || url.scheme() == "data"
        || (url.scheme() == "blob" && Url::parse(url.path()).is_ok_and(|origin| allowed(&origin)))
}

pub(super) fn handle(view: Webview, event: DownloadEvent<'_>, events: &Channel<Page>) -> bool {
    let ok = match event {
        DownloadEvent::Requested {
            url,
            destination: path,
        } => {
            let target = path
                .file_name()
                .and_then(|s| s.to_str())
                .filter(|_| allowed_download(&url))
                .and_then(|name| destination(&folder(&view).ok()?, name).ok());
            if let Some(target) = target {
                *path = target;
                return true;
            }
            false
        }
        // WebKit never returns a path on completion. Refresh from the local folder.
        DownloadEvent::Finished { success, .. } => success,
        _ => return false,
    };
    let _ = events.send(Page::Download { ok });
    ok
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Sandbox(PathBuf);

    impl Sandbox {
        fn new() -> Self {
            let path = std::env::temp_dir().join(format!("vis-browser-{}", directory_id()));
            fs::create_dir(&path).unwrap();
            Self(path)
        }
    }

    impl Drop for Sandbox {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn downloads_with_the_same_name_never_overwrite_another_file() {
        let sandbox = Sandbox::new();
        let folder = root(&sandbox.0).unwrap();
        assert!(list(&folder).unwrap().is_empty());
        let a = save(&folder, "sample.png", b"first").unwrap();
        let b = save(&folder, "sample.png", b"second").unwrap();
        assert_ne!(a.id, b.id);
        assert_eq!(list(&folder).unwrap().len(), 2);
        assert_eq!(a.name, "sample.png");
        assert_eq!(b.bytes, 6);
        assert_eq!(
            fs::read(resolve(&folder, &a.id).unwrap()).unwrap(),
            b"first"
        );
        let json = serde_json::to_string(&b).unwrap();
        assert!(json.contains("modifiedAt"));
        assert!(!json.contains(folder.to_str().unwrap()));
    }

    #[test]
    fn only_plain_names_and_owned_download_ids_are_accepted() {
        let sandbox = Sandbox::new();
        let folder = root(&sandbox.0).unwrap();
        for value in [
            "",
            ".",
            "..",
            ".env",
            "a/b",
            "a\\b",
            "foo:bar",
            "a\0b",
            "a\u{202e}jpg",
        ] {
            assert!(destination(&folder, value).is_err());
            assert!(resolve(&folder, value).is_err());
        }
        assert!(fs::read_dir(&folder).unwrap().next().is_none());
    }

    #[test]
    #[cfg(unix)]
    fn symlinks_are_never_listed_or_followed() {
        use std::os::unix::fs::symlink;
        let sandbox = Sandbox::new();
        let outside = sandbox.0.join("other");
        fs::create_dir(&outside).unwrap();
        let folder = sandbox.0.join("Vis Browser");
        symlink(&outside, &folder).unwrap();
        assert!(root(&sandbox.0).is_err());
        fs::remove_file(&folder).unwrap();
        let folder = root(&sandbox.0).unwrap();
        let id = directory_id();
        symlink(&outside, folder.join(&id)).unwrap();
        let external_file = outside.join("example.txt");
        fs::write(&external_file, b"outside").unwrap();
        let path = destination(&folder, "file.txt").unwrap();
        symlink(external_file, &path).unwrap();
        assert!(resolve(&folder, &id).is_err());
        assert!(
            resolve(
                &folder,
                path.parent()
                    .unwrap()
                    .file_name()
                    .unwrap()
                    .to_str()
                    .unwrap()
            )
            .is_err()
        );
        assert!(list(&folder).unwrap().is_empty());
    }
}
