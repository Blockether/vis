//! Native file adapter for the shared configuration reader.

use std::{cell::RefCell, collections::VecDeque, env, fmt, fs, io, path::Path, sync::Mutex};

use crate::discovery::{lock, write_atomic};
use vis_config::{ConfigError, ConfigFiles, ConfigFuture, ConfigPaths, FileEdit, FileSet};

const PARSED_ENTRIES: usize = 8;
const PARSED_INPUT_LIMIT: usize = 32 * 1024;

#[derive(Default)]
pub struct NativeConfigFiles {
    parsed: RefCell<VecDeque<(String, Option<serde_json::Value>)>>,
}

impl fmt::Debug for NativeConfigFiles {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeConfigFiles")
            .finish_non_exhaustive()
    }
}

impl NativeConfigFiles {
    fn parse_cached(
        &self,
        text: &str,
        parse: impl FnOnce(&str) -> Option<serde_json::Value>,
    ) -> Option<serde_json::Value> {
        let Some(mut budget) = PARSED_INPUT_LIMIT.checked_sub(text.len()) else {
            return parse(text);
        };
        let mut entries = self.parsed.borrow_mut();
        if let Some(position) = entries.iter().position(|(key, _)| key == text)
            && let Some(entry) = entries.remove(position)
        {
            let value = entry.1.clone();
            entries.push_front(entry);
            return value;
        }
        let value = parse(text);
        if value.as_ref().is_none_or(|value| fits(value, &mut budget)) {
            entries.push_front((text.into(), value.clone()));
            entries.truncate(PARSED_ENTRIES);
        }
        value
    }
}

// YAML aliases can expand the decoded value beyond the size of the source.
fn fits(value: &serde_json::Value, remaining: &mut usize) -> bool {
    use serde_json::Value;

    fn take(remaining: &mut usize, bytes: usize) -> bool {
        if let Some(next) = remaining.checked_sub(bytes) {
            *remaining = next;
            true
        } else {
            false
        }
    }

    take(remaining, size_of::<Value>())
        && match value {
            Value::String(text) => take(remaining, text.len()),
            Value::Array(values) => values.iter().all(|value| fits(value, remaining)),
            Value::Object(map) => map.iter().all(|(key, value)| {
                take(remaining, size_of::<String>())
                    && take(remaining, key.len())
                    && fits(value, remaining)
            }),
            _ => true,
        }
}

impl ConfigFiles for NativeConfigFiles {
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, FileSet> {
        Box::pin(async move {
            tokio::task::spawn_blocking(move || read(&paths))
                .await
                .map_err(|_| ConfigError::Io)
        })
    }

    fn write(&self, paths: ConfigPaths, expected: FileSet, edit: FileEdit) -> ConfigFuture<'_, ()> {
        Box::pin(async move {
            tokio::task::spawn_blocking(move || write(&paths, expected, edit))
                .await
                .map_err(|_| ConfigError::Io)?
        })
    }

    fn parse(&self, text: &str) -> Option<serde_json::Value> {
        self.parse_cached(text, vis_config::yaml::read)
    }

    fn format(&self, value: &serde_json::Value) -> String {
        vis_config::yaml::write(value)
    }

    fn env(&self, name: &str) -> Option<String> {
        env::var(name).ok()
    }
}

fn read(paths: &ConfigPaths) -> FileSet {
    let overlay_alias = paths.overlay_dir().is_some_and(|overlay| {
        overlay == paths.home
            || fs::canonicalize(overlay)
                .ok()
                .zip(fs::canonicalize(&paths.home).ok())
                .is_some_and(|(a, b)| a == b)
    });
    let text = paths
        .all()
        .into_iter()
        .filter_map(|path| {
            if !fs::metadata(&path).is_ok_and(|m| m.is_file()) {
                return None;
            }
            fs::read_to_string(&path).ok().map(|text| (path, text))
        })
        .collect();
    FileSet {
        text,
        overlay_alias,
        ..FileSet::default()
    }
}

fn private_directory(path: &Path) -> io::Result<()> {
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        builder.mode(0o700);
    }
    builder.create(path)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(path, fs::Permissions::from_mode(0o700))?;
    }
    Ok(())
}

fn write(paths: &ConfigPaths, expected: FileSet, edit: FileEdit) -> Result<(), ConfigError> {
    let home = Path::new(&paths.home);
    let state = home.join("state.yml");
    let path = Path::new(&edit.path);
    let dir = path.parent().ok_or(ConfigError::Io)?;
    if path != state && paths.overlay_dir().as_deref().map(Path::new) != Some(dir) {
        return Err(ConfigError::Io);
    }
    private_directory(home).map_err(|_| ConfigError::Io)?;
    // POSIX record locks serialize processes, but not threads in one process.
    static WRITER: Mutex<()> = Mutex::new(());
    let _writer = WRITER.lock().map_err(|_| ConfigError::Io)?;
    let _lock = lock(&home.join("state.yml.lock")).map_err(|_| ConfigError::Io)?;
    let now = read(paths);
    if path != state && now.overlay_alias {
        return Err(ConfigError::Alias);
    }
    if now != expected {
        return Err(ConfigError::Conflict);
    }
    let Some(text) = edit.text else {
        return match fs::remove_file(path) {
            Ok(()) => Ok(()),
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(_) => Err(ConfigError::Io),
        };
    };
    private_directory(dir).map_err(|_| ConfigError::Io)?;
    write_atomic(path, text.as_bytes()).map_err(|_| ConfigError::Io)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reuses_exact_yaml_bytes_but_reads_changes() {
        let files = NativeConfigFiles::default();
        let first = files.parse("model: small").unwrap();
        let second = files.parse("model: large").unwrap();
        assert_ne!(first, second);
        assert_eq!(
            files.parse_cached("model: small", |_| panic!("already parsed")),
            Some(first)
        );
        assert_eq!(files.parse("model: large"), Some(second));
    }

    #[test]
    fn does_not_keep_an_expanded_value_over_the_cache_budget() {
        let files = NativeConfigFiles::default();
        let text = "small source";
        let large = serde_json::Value::String("x".repeat(PARSED_INPUT_LIMIT));
        assert_eq!(
            files.parse_cached(text, |_| Some(large.clone())),
            Some(large)
        );
        assert_eq!(files.parse_cached(text, |_| None), None);
    }
}
