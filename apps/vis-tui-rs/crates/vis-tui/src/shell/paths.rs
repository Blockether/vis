//! Keep native paths for file I/O and slash paths for display.

use std::{
    borrow::Cow,
    path::{Component, Path, PathBuf},
};

pub fn unixify(path: &str) -> Cow<'_, str> {
    if path.contains('\\') {
        Cow::Owned(path.replace('\\', "/"))
    } else {
        Cow::Borrowed(path)
    }
}

pub fn expand_home(path: &str, home: &Path) -> PathBuf {
    if home.as_os_str().is_empty() {
        return path.into();
    }
    if path == "~" {
        return home.into();
    }
    path.strip_prefix("~/")
        .or_else(|| path.strip_prefix("~\\"))
        .map_or_else(
            || path.into(),
            |suffix| {
                // Past the leading tilde, the suffix is relative to home.
                home.join(suffix.trim_start_matches(std::path::is_separator))
            },
        )
}

fn normalize(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir if out.file_name().is_some() => {
                out.pop();
            }
            Component::ParentDir if out.has_root() => {}
            component => out.push(component.as_os_str()),
        }
    }
    out
}

pub fn abbreviate_home<'a>(path: &'a str, home: &Path) -> Cow<'a, str> {
    let absolute = Path::new(path);
    if absolute.is_absolute() && home.is_absolute() {
        let absolute = normalize(absolute);
        if let Ok(relative) = absolute.strip_prefix(normalize(home)) {
            return Cow::Owned(format!("~/{}", unixify(&relative.to_string_lossy())));
        }
    }
    Cow::Borrowed(path)
}

pub(super) fn user_home() -> PathBuf {
    std::env::var_os("HOME")
        .or_else(|| std::env::var_os("USERPROFILE"))
        .unwrap_or_default()
        .into()
}

pub(crate) fn saved_artifacts_dir() -> PathBuf {
    let home = user_home();
    let config = std::env::var_os("XDG_CONFIG_HOME")
        .filter(|value| !value.is_empty())
        .map_or_else(|| home.join(".config"), PathBuf::from);
    let dirs = std::fs::read_to_string(config.join("user-dirs.dirs")).ok();
    downloads_dir(&home, dirs.as_deref()).join("Vis Artifacts")
}

pub fn downloads_dir(home: &Path, user_dirs: Option<&str>) -> PathBuf {
    if let Some(user_dirs) = user_dirs {
        for line in user_dirs.lines() {
            if let Some(value) = line
                .trim_start()
                .strip_prefix("XDG_DOWNLOAD_DIR")
                .and_then(|line| line.trim_start().strip_prefix('='))
                .and_then(|line| line.trim_start().strip_prefix('"'))
                .and_then(|line| line.split_once('"'))
                .map(|(value, _)| value.replace("$HOME", &home.to_string_lossy()))
                && !value.is_empty()
            {
                if value.starts_with('/') {
                    return value.into();
                }
                break;
            }
        }
    }
    home.join("Downloads")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn desktop_downloads_dir_and_fallback() {
        let home = Path::new("/home/u");
        assert_eq!(
            downloads_dir(
                home,
                Some("# xdg\nXDG_DESKTOP_DIR=\"$HOME/Pulpit\"\nXDG_DOWNLOAD_DIR=\"$HOME/Pobrane\"")
            ),
            home.join("Pobrane")
        );
        assert_eq!(
            downloads_dir(home, Some("XDG_DOWNLOAD_DIR=\"/data/dl\"")),
            Path::new("/data/dl")
        );
        for value in [
            None,
            Some(""),
            Some("XDG_DESKTOP_DIR=\"$HOME/Desktop\""),
            Some("XDG_DOWNLOAD_DIR=\"rel\""),
        ] {
            assert_eq!(downloads_dir(home, value), home.join("Downloads"));
        }
    }

    #[cfg(unix)]
    #[test]
    fn home_matches_only_complete_path_components() {
        let home = Path::new("/home/u");
        assert_eq!(abbreviate_home("/home/u", home), "~/");
        assert_eq!(abbreviate_home("/home/u/repo/../work", home), "~/work");
        assert_eq!(abbreviate_home("/home/user/repo", home), "/home/user/repo");
        assert_eq!(abbreviate_home("work/a", home), "work/a");
        assert_eq!(expand_home("~user/work", home), Path::new("~user/work"));
        assert_eq!(expand_home("~\\work", home), home.join("work"));
        assert_eq!(unixify("a\\b\\c"), "a/b/c");
    }
}
