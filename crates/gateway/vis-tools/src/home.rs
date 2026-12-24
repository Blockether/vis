//! Show the user home as `~` in text that the model or the user reads.

use serde_json::Value;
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

/// Show the home as `~` in an error. File text stays exact, so an edit can match it.
pub fn tilde_result(result: &mut crate::HostResult, home: &Path) {
    let text = match result {
        crate::HostResult::Error { error, .. } => error,
        crate::HostResult::Value { value } => {
            let Some(Value::String(text)) = value.pointer_mut("/__vis_file_error__/message") else {
                return;
            };
            text
        }
    };
    *text = tilde(text, home);
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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
        let mut error = crate::HostResult::Error {
            error: "/Users/ann/secret: denied".into(),
            error_data: None,
            cancelled: None,
        };
        tilde_result(&mut error, home);
        assert!(
            matches!(error, crate::HostResult::Error { ref error, .. } if error == "~/secret: denied")
        );
        let mut value = crate::HostResult::Value {
            value: json!({"out":"/Users/ann/a"}),
        };
        tilde_result(&mut value, home);
        assert!(
            matches!(value, crate::HostResult::Value { ref value } if value["out"] == "/Users/ann/a")
        );
    }
}
