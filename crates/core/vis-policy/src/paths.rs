use std::{
    borrow::Cow,
    path::{Component, Path},
};

#[cfg(any(windows, test))]
use std::{ffi::OsStr, ffi::OsString};

pub(crate) fn canonical_path(path: &Path) -> bool {
    path.is_absolute()
        && !path
            .components()
            .any(|c| matches!(c, Component::ParentDir | Component::CurDir))
        && !path.as_os_str().as_encoded_bytes().contains(&0)
}

pub(crate) fn path_starts_with(path: &Path, root: &Path) -> bool {
    normalized_path(path).starts_with(normalized_path(root))
}

pub(crate) fn normalized_path(path: &Path) -> Cow<'_, Path> {
    #[cfg(windows)]
    {
        match normalized_windows_path(path.as_os_str()) {
            Cow::Borrowed(name) => Cow::Borrowed(Path::new(name)),
            Cow::Owned(name) => Cow::Owned(name.into()),
        }
    }
    #[cfg(not(windows))]
    Cow::Borrowed(path)
}

// Keep the original name if a slash would change meaning without the verbatim prefix.
#[cfg(any(windows, test))]
fn normalized_windows_path(name: &OsStr) -> Cow<'_, OsStr> {
    if let Some(tail) = strip_prefix(name, r"\\?\") {
        let bytes = tail.as_encoded_bytes();
        if !bytes.contains(&b'/') {
            if matches!(bytes, [b'A'..=b'Z' | b'a'..=b'z', b':', b'\\', ..]) {
                return Cow::Borrowed(tail);
            }
            if let Some(unc) = strip_prefix(tail, r"UNC\") {
                let mut parts = unc.as_encoded_bytes().split(|&c| c == b'\\');
                if parts.next().is_some_and(|p| !p.is_empty())
                    && parts.next().is_some_and(|p| !p.is_empty())
                {
                    let mut plain = OsString::from(r"\\");
                    plain.push(unc);
                    return Cow::Owned(plain);
                }
            }
        }
    }
    Cow::Borrowed(name)
}

#[cfg(any(windows, test))]
fn strip_prefix<'a>(name: &'a OsStr, prefix: &str) -> Option<&'a OsStr> {
    let tail = name.as_encoded_bytes().strip_prefix(prefix.as_bytes())?;
    // SAFETY: The split is at the end of a valid UTF-8 prefix of this OsStr.
    Some(unsafe { OsStr::from_encoded_bytes_unchecked(tail) })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn verbatim_drive_and_unc_have_plain_names() {
        for (verbatim, plain) in [
            (r"\\?\C:\work\src", r"C:\work\src"),
            (r"\\?\c:\", r"c:\"),
            (r"\\?\UNC\server\share\src", r"\\server\share\src"),
            (r"\\?\UNC\server\share", r"\\server\share"),
        ] {
            assert_eq!(
                normalized_windows_path(OsStr::new(verbatim)),
                OsStr::new(plain)
            );
            assert_eq!(
                normalized_windows_path(OsStr::new(plain)),
                OsStr::new(plain)
            );
        }
        for name in [
            r"\\?\Volume{guid}\path",
            r"\\.\COM1",
            r"\\?\C:relative",
            r"\\?\C:\a/b",
            "/unix",
        ] {
            assert_eq!(normalized_windows_path(OsStr::new(name)), OsStr::new(name));
        }
    }
}
