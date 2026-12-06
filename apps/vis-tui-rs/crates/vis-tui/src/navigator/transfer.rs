//! Session export and import paths and file operations.

use std::{
    fs::{self, File, OpenOptions},
    io::{self, Write},
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};

use vis_tui_wire::navigator::ExportFormat;

pub struct Format {
    pub id: ExportFormat,
    pub label: &'static str,
    pub extension: &'static str,
    pub key: char,
    pub description: &'static str,
}

pub const FORMATS: [Format; 4] = [
    Format {
        id: ExportFormat::Html,
        label: "HTML",
        extension: "html",
        key: 'h',
        description: "One page that opens in a browser",
    },
    Format {
        id: ExportFormat::Markdown,
        label: "Markdown",
        extension: "md",
        key: 'm',
        description: "The text of each turn",
    },
    Format {
        id: ExportFormat::Atif,
        label: "ATIF (.json)",
        extension: "json",
        key: 'a',
        description: "A trajectory that Vis can import",
    },
    Format {
        id: ExportFormat::Snapshot,
        label: "Snapshot",
        extension: "vissnap",
        key: 's',
        description: "A file that Vis imports as a new session",
    },
];

pub fn file_name(title: Option<&str>, session: &str, extension: &str) -> String {
    let mut slug = String::new();
    let mut separator = false;
    for ch in title
        .unwrap_or_default()
        .chars()
        .flat_map(char::to_lowercase)
    {
        if ch.is_ascii_lowercase() || ch.is_ascii_digit() {
            if separator && !slug.is_empty() {
                slug.push('-');
            }
            separator = false;
            slug.push(ch);
            if slug.len() >= 48 {
                break;
            }
        } else {
            separator = true;
        }
    }
    slug.truncate(slug.len().min(48));
    let slug = slug.trim_end_matches('-');
    let slug = if slug.is_empty() { "vis-session" } else { slug };
    let session: String = session.chars().take(8).collect();
    format!("{slug}-{session}.{extension}")
}

static TEMP_ID: AtomicU64 = AtomicU64::new(0);

/// Replace an export only after its complete bytes are available in the same folder.
pub fn write_export(dir: &Path, name: &str, data: &[u8]) -> io::Result<PathBuf> {
    if name.is_empty() || matches!(name, "." | "..") || name.contains(['/', '\\']) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "Expected one file name",
        ));
    }
    fs::create_dir_all(dir)?;
    let target = dir.join(name);
    let (temp, mut file) = loop {
        let sequence = TEMP_ID.fetch_add(1, Ordering::Relaxed);
        let temp = dir.join(format!(".{name}.{}.{}.tmp", std::process::id(), sequence));
        match OpenOptions::new().write(true).create_new(true).open(&temp) {
            Ok(file) => break (temp, file),
            Err(err) if err.kind() == io::ErrorKind::AlreadyExists => (),
            Err(err) => return Err(err),
        }
    };
    let result = file.write_all(data);
    drop(file);
    let result = result.and_then(|()| fs::rename(&temp, &target));
    if result.is_err() {
        let _ = fs::remove_file(temp);
    }
    result.map(|()| target)
}

pub fn expand_home(path: &str, home: Option<&Path>) -> PathBuf {
    if let Some(home) = home {
        if path == "~" {
            return home.into();
        }
        if let Some(suffix) = path.strip_prefix("~/").or_else(|| path.strip_prefix("~\\")) {
            return home.join(suffix.trim_start_matches(['/', '\\']));
        }
    }
    path.into()
}

pub fn import_file(typed: &str, home: Option<&Path>) -> Option<PathBuf> {
    let typed = typed.trim();
    let typed = ['\'', '"']
        .into_iter()
        .find_map(|quote| typed.strip_prefix(quote)?.strip_suffix(quote))
        .unwrap_or(typed);
    if typed.is_empty() {
        return None;
    }
    let path = expand_home(typed, home);
    let file = File::open(&path).ok()?;
    file.metadata().ok()?.is_file().then_some(path)
}

pub fn ancestor_roots(path: &Path) -> io::Result<Vec<PathBuf>> {
    let mut existing = path.to_path_buf();
    let mut suffix = Vec::new();
    let resolved = loop {
        match fs::canonicalize(&existing) {
            Ok(mut root) => {
                for name in suffix.into_iter().rev() {
                    root.push(name);
                }
                break root;
            }
            Err(err) if err.kind() == io::ErrorKind::NotFound => {
                let Some(name) = existing.file_name() else {
                    return Err(err);
                };
                suffix.push(name.to_owned());
                existing.pop();
                if existing.as_os_str().is_empty() {
                    existing.push(".");
                }
            }
            Err(err) => return Err(err),
        }
    };
    Ok(resolved.ancestors().map(Path::to_path_buf).collect())
}
