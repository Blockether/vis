//! Put the command folder on `PATH`, and take it off again.
//!
//! macOS and Linux: a `# Vis Agent command` block in the shell profile, the same
//! block as the old shell installer wrote. Windows: the folder in the `Path`
//! value of the user environment (`HKEY_CURRENT_USER\Environment`).
use crate::{
    paths::{Env, user_home},
    state::PathEntry,
};
use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_contract::env::Var;

pub(crate) const MARK: &str = "# Vis Agent command";

/// The folder in the shell syntax: unquoted when it is safe, else in single quotes.
pub(crate) fn shell_quote(text: &str) -> String {
    if !text.is_empty()
        && text
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"/._-+@%:,".contains(&b))
    {
        return text.to_owned();
    }
    format!("'{}'", text.replace('\'', "'\\''"))
}

/// The profile line for `dir`.
pub(crate) fn profile_line(env: &Env, dir: &Path) -> String {
    if user_home(env).is_some_and(|home| home.join(".local").join("bin") == dir) {
        return "export PATH=\"$HOME/.local/bin:$PATH\"".to_owned();
    }
    format!("export PATH={}:$PATH", shell_quote(&dir.to_string_lossy()))
}

/// The profile file of the user's shell.
pub(crate) fn profile_file(env: &Env) -> Option<PathBuf> {
    let home = user_home(env)?;
    let shell = env.text(Var::Shell).unwrap_or_default();
    Some(if shell.ends_with("/zsh") {
        env.get(Var::ZshFolder)
            .map_or_else(|| home.clone(), PathBuf::from)
            .join(".zshrc")
    } else if shell.ends_with("/bash") {
        if cfg!(target_os = "macos") {
            home.join(".bash_profile")
        } else {
            home.join(".bashrc")
        }
    } else {
        home.join(".profile")
    })
}

pub(crate) fn on_path(env: &Env, dir: &Path) -> bool {
    env.get(Var::Path)
        .is_some_and(|path| std::env::split_paths(&path).any(|entry| same_dir(&entry, dir)))
}

fn same_dir(a: &Path, b: &Path) -> bool {
    let normal = |path: &Path| {
        let text = path
            .to_string_lossy()
            .trim_end_matches(['/', '\\'])
            .to_owned();
        if cfg!(windows) {
            text.to_lowercase()
        } else {
            text
        }
    };
    normal(a) == normal(b)
}

/// The profile text without the block for `line`.
pub(crate) fn without_block(text: &str, line: &str) -> String {
    let lines: Vec<&str> = text.lines().collect();
    let mut drop = vec![false; lines.len()];
    for (at, current) in lines.iter().enumerate() {
        let next = at.checked_add(1).and_then(|next| lines.get(next));
        if *current != MARK || next != Some(&line) {
            continue;
        }
        let blank_before = at
            .checked_sub(1)
            .filter(|before| lines.get(*before) == Some(&""));
        for index in [blank_before, Some(at), at.checked_add(1)]
            .into_iter()
            .flatten()
        {
            if let Some(slot) = drop.get_mut(index) {
                *slot = true;
            }
        }
    }
    let mut out: String = lines
        .iter()
        .zip(drop)
        .filter(|(_, dropped)| !dropped)
        .map(|(line, _)| format!("{line}\n"))
        .collect();
    if !text.ends_with('\n') && out.ends_with('\n') && !text.is_empty() {
        out.pop();
    }
    out
}

#[cfg(test)]
fn has_block(text: &str, line: &str) -> bool {
    without_block(text, line) != text
}

/// Add the folder to `PATH` for new shells. `None` when it is already there.
pub(crate) fn add(env: &Env, dir: &Path) -> io::Result<Option<PathEntry>> {
    if cfg!(windows) {
        return windows::add(dir);
    }
    if on_path(env, dir) {
        return Ok(None);
    }
    let file = profile_file(env)
        .ok_or_else(|| io::Error::other("Set HOME to change the shell profile"))?;
    let line = profile_line(env, dir);
    let text = fs::read_to_string(&file).unwrap_or_default();
    if !text.lines().any(|existing| existing == line) {
        let mut next = text;
        if !next.is_empty() && !next.ends_with('\n') {
            next.push('\n');
        }
        next.push_str(&format!("\n{MARK}\n{line}\n"));
        fs::write(&file, next)?;
    }
    Ok(Some(PathEntry::Profile { file, line }))
}

/// Remove the PATH change. `Ok(false)` when there was nothing to remove.
pub(crate) fn remove(entry: &PathEntry) -> io::Result<bool> {
    match entry {
        PathEntry::Profile { file, line } => {
            let Ok(text) = fs::read_to_string(file) else {
                return Ok(false);
            };
            let next = without_block(&text, line);
            if next == text {
                return Ok(false);
            }
            fs::write(file, next)?;
            Ok(true)
        }
        PathEntry::WindowsUser { dir } => windows::remove(dir),
    }
}

/// The user `Path` value without one folder, or `None` when it does not contain it.
#[cfg_attr(
    all(not(windows), not(test)),
    expect(dead_code, reason = "Only Windows has a user Path value.")
)]
pub(crate) fn path_without(value: &str, dir: &Path) -> Option<String> {
    let parts: Vec<&str> = value.split(';').collect();
    let kept: Vec<&str> = parts
        .iter()
        .copied()
        .filter(|part| !same_dir(Path::new(part), dir))
        .collect();
    (kept.len() != parts.len()).then(|| kept.join(";"))
}

#[cfg_attr(
    all(not(windows), not(test)),
    expect(dead_code, reason = "Only Windows has a user Path value.")
)]
pub(crate) fn path_with(value: &str, dir: &Path) -> Option<String> {
    if value.split(';').any(|part| same_dir(Path::new(part), dir)) {
        return None;
    }
    let dir = dir.to_string_lossy();
    Some(if value.trim().is_empty() {
        dir.into_owned()
    } else {
        format!("{};{dir}", value.trim_end_matches(';'))
    })
}

#[cfg(windows)]
mod windows {
    use super::{path_with, path_without};
    use crate::state::PathEntry;
    use std::{
        ffi::OsString, io, os::windows::ffi::OsStrExt, os::windows::ffi::OsStringExt, path::Path,
    };
    use windows_sys::Win32::{
        Foundation::ERROR_FILE_NOT_FOUND,
        System::Registry::{
            HKEY, HKEY_CURRENT_USER, KEY_READ, KEY_WRITE, REG_EXPAND_SZ, RegCloseKey,
            RegOpenKeyExW, RegQueryValueExW, RegSetValueExW,
        },
        UI::WindowsAndMessaging::{
            HWND_BROADCAST, SMTO_ABORTIFHUNG, SendMessageTimeoutW, WM_SETTINGCHANGE,
        },
    };

    fn wide(text: &str) -> Vec<u16> {
        std::ffi::OsStr::new(text)
            .encode_wide()
            .chain([0])
            .collect()
    }

    struct Key(HKEY);

    impl Drop for Key {
        fn drop(&mut self) {
            // SAFETY: the key is open and is closed once.
            unsafe { RegCloseKey(self.0) };
        }
    }

    fn open() -> io::Result<Key> {
        let name = wide("Environment");
        let mut key: HKEY = std::ptr::null_mut();
        // SAFETY: the name is a terminated wide string and the key pointer is valid.
        let status = unsafe {
            RegOpenKeyExW(
                HKEY_CURRENT_USER,
                name.as_ptr(),
                0,
                KEY_READ | KEY_WRITE,
                &raw mut key,
            )
        };
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        Ok(Key(key))
    }

    fn read(key: &Key) -> io::Result<String> {
        let name = wide("Path");
        let mut size: u32 = 0;
        // SAFETY: a null buffer asks only for the size.
        let status = unsafe {
            RegQueryValueExW(
                key.0,
                name.as_ptr(),
                std::ptr::null(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                &raw mut size,
            )
        };
        if status == ERROR_FILE_NOT_FOUND {
            return Ok(String::new());
        }
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        let mut buffer = vec![
            0u16;
            usize::try_from(size)
                .unwrap_or(0)
                .div_ceil(2)
                .saturating_add(1)
        ];
        let mut bytes = u32::try_from(buffer.len().saturating_mul(2)).unwrap_or(u32::MAX);
        // SAFETY: the buffer holds `bytes` bytes.
        let status = unsafe {
            RegQueryValueExW(
                key.0,
                name.as_ptr(),
                std::ptr::null(),
                std::ptr::null_mut(),
                buffer.as_mut_ptr().cast(),
                &raw mut bytes,
            )
        };
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        let length = buffer
            .iter()
            .position(|unit| *unit == 0)
            .unwrap_or(buffer.len());
        Ok(
            OsString::from_wide(buffer.get(..length).unwrap_or_default())
                .to_string_lossy()
                .into_owned(),
        )
    }

    fn write(key: &Key, value: &str) -> io::Result<()> {
        let name = wide("Path");
        let data = wide(value);
        let bytes = u32::try_from(data.len().saturating_mul(2)).map_err(io::Error::other)?;
        // SAFETY: the data is a terminated wide string of `bytes` bytes.
        let status = unsafe {
            RegSetValueExW(
                key.0,
                name.as_ptr(),
                0,
                REG_EXPAND_SZ,
                data.as_ptr().cast(),
                bytes,
            )
        };
        if status != 0 {
            return Err(io::Error::from_raw_os_error(
                i32::try_from(status).unwrap_or(i32::MAX),
            ));
        }
        broadcast();
        Ok(())
    }

    /// Tell Explorer and new shells that the environment changed.
    fn broadcast() {
        let area = wide("Environment");
        let lparam = isize::try_from(area.as_ptr().addr()).unwrap_or(0);
        // SAFETY: the area string lives until the call returns.
        unsafe {
            SendMessageTimeoutW(
                HWND_BROADCAST,
                WM_SETTINGCHANGE,
                0,
                lparam,
                SMTO_ABORTIFHUNG,
                5000,
                std::ptr::null_mut(),
            )
        };
    }

    pub(super) fn add(dir: &Path) -> io::Result<Option<PathEntry>> {
        let key = open()?;
        let Some(next) = path_with(&read(&key)?, dir) else {
            return Ok(None);
        };
        write(&key, &next)?;
        Ok(Some(PathEntry::WindowsUser {
            dir: dir.to_owned(),
        }))
    }

    pub(super) fn remove(dir: &Path) -> io::Result<bool> {
        let key = open()?;
        let Some(next) = path_without(&read(&key)?, dir) else {
            return Ok(false);
        };
        write(&key, &next)?;
        Ok(true)
    }
}

#[cfg(not(windows))]
mod windows {
    use crate::state::PathEntry;
    use std::{io, path::Path};

    pub(super) fn add(_dir: &Path) -> io::Result<Option<PathEntry>> {
        Err(io::Error::other(
            "The Windows user environment exists only on Windows",
        ))
    }

    pub(super) fn remove(_dir: &Path) -> io::Result<bool> {
        Err(io::Error::other(
            "The Windows user environment exists only on Windows",
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn quoting_matches_the_old_installer_for_plain_paths() {
        for (path, expected) in [
            ("/opt/vis/bin", "/opt/vis/bin"),
            ("/a b", "'/a b'"),
            ("/it's", "'/it'\\''s'"),
        ] {
            assert_eq!(shell_quote(path), expected, "{path}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn profile_block_add_and_remove() {
        let dir = std::env::temp_dir().join(format!("vis-agent-profile-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let home = dir.to_string_lossy().into_owned();
        let env = Env::fixed(&[
            (Var::Home, &home),
            (Var::Shell, "/bin/zsh"),
            (Var::Path, "/usr/bin"),
        ]);
        let bin = dir.join(".local/bin");
        fs::write(dir.join(".zshrc"), "alias ll='ls -l'").unwrap();
        let entry = add(&env, &bin).unwrap().unwrap();
        let text = fs::read_to_string(dir.join(".zshrc")).unwrap();
        assert_eq!(
            text,
            "alias ll='ls -l'\n\n# Vis Agent command\nexport PATH=\"$HOME/.local/bin:$PATH\"\n"
        );
        // A second install adds no second block.
        assert_eq!(add(&env, &bin).unwrap(), Some(entry.clone()));
        assert_eq!(fs::read_to_string(dir.join(".zshrc")).unwrap(), text);
        assert!(remove(&entry).unwrap());
        assert_eq!(
            fs::read_to_string(dir.join(".zshrc")).unwrap(),
            "alias ll='ls -l'\n"
        );
        assert!(!remove(&entry).unwrap());
        let on = Env::fixed(&[
            (Var::Home, &home),
            (Var::Path, &format!("/usr/bin:{}", bin.display())),
        ]);
        assert_eq!(add(&on, &bin).unwrap(), None);
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn block_removal_keeps_other_lines() {
        let line = "export PATH=/x:$PATH";
        let text = format!("a\n\n{MARK}\n{line}\nb\n{line}\n");
        assert_eq!(without_block(&text, line), format!("a\nb\n{line}\n"));
        assert!(has_block(&text, line));
        assert!(!has_block("a\n", line));
    }

    #[test]
    fn windows_path_values() {
        let dir = Path::new(r"C:\Users\u\AppData\Local\Vis\bin");
        assert_eq!(
            path_with("", dir).as_deref(),
            Some(r"C:\Users\u\AppData\Local\Vis\bin")
        );
        assert_eq!(
            path_with(r"C:\a;", dir).as_deref(),
            Some(r"C:\a;C:\Users\u\AppData\Local\Vis\bin")
        );
        assert_eq!(
            path_with(r"C:\a;C:\Users\u\AppData\Local\Vis\bin\", dir),
            None
        );
        assert_eq!(
            path_without(r"C:\a;C:\Users\u\AppData\Local\Vis\bin;C:\b", dir).as_deref(),
            Some(r"C:\a;C:\b")
        );
        assert_eq!(path_without(r"C:\a", dir), None);
    }
}
