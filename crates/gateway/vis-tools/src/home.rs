//! Show the user home as `~` in text that the model or the user reads.

use std::{borrow::Cow, path::Path};

/// Shorten a path label, not an arbitrary string or a path used for I/O.
pub(crate) fn path_label<'a>(path: &'a str, home: Option<&Path>) -> Cow<'a, str> {
    let Some(home) = home.filter(|home| home.is_absolute() && home.parent().is_some()) else {
        return path.into();
    };
    match Path::new(path).strip_prefix(home) {
        Ok(tail) if tail.as_os_str().is_empty() => "~".into(),
        Ok(tail) => format!("~/{}", tail.display()).into(),
        Err(_) => path.into(),
    }
}

/// Replace each whole `home` path in `text` with `~`. A longer name such as
/// `/Users/ann2` for the home `/Users/ann` stays as it is.
pub fn tilde(text: &str, home: &Path) -> String {
    let Some(home) = home.to_str().map(|h| h.trim_end_matches('/')) else {
        return text.to_owned();
    };
    if home.is_empty() {
        return text.to_owned();
    }
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(home) {
        let (before, after) = rest.split_at(at);
        let tail = after.get(home.len()..).unwrap_or_default();
        out.push_str(before);
        let whole = tail
            .chars()
            .next()
            .is_none_or(|c| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '.')));
        out.push_str(if whole { "~" } else { home });
        rest = tail;
    }
    out.push_str(rest);
    out
}

impl crate::Error {
    /// Show the home as `~` in the message. File text stays exact, so an edit can match it.
    pub(crate) fn with_tilde(mut self, home: Option<&Path>) -> Self {
        if let Some(home) = home {
            self.message = tilde(&self.message, home);
        }
        self
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_home_reads_as_a_tilde_in_errors() {
        let home = Path::new("/Users/ann");
        assert_eq!(
            tilde("ls: /Users/ann/.vis: Operation not permitted", home),
            "ls: ~/.vis: Operation not permitted"
        );
        assert_eq!(tilde("cd /Users/ann", home), "cd ~");
        assert_eq!(
            tilde("/Users/ann2/x, /Users/ann.bak, /Users/ann,", home),
            "/Users/ann2/x, /Users/ann.bak, ~,"
        );
        let denied = crate::Error::tool("/Users/ann/secret: denied");
        assert_eq!(denied.with_tilde(Some(home)).message, "~/secret: denied");
    }
}
