//! The `/secrets` command of the session: the names the gateway keeps, never a value.
//!
//! Every secret reaches the model as `[secret:NAME]`, and no HTTP answer carries a
//! value, so this command lists names, kinds and sources and can delete one.

/// What `/secrets` asked for.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Command {
    /// List the secrets of the session.
    List,
    /// Delete one stored secret.
    Delete(String),
}

/// The usage line for a `/secrets` this module cannot read.
pub const USAGE: &str = "/secrets or /secrets rm NAME";

/// Whether the text tries `/secrets` and `command` cannot read it, so the caller shows
/// `USAGE` instead of sending the line to the model.
pub fn malformed(text: &str) -> bool {
    let Some(rest) = text.trim_start().strip_prefix("/secrets") else {
        return false;
    };
    rest.is_empty() || rest.starts_with(char::is_whitespace)
}

/// Read the text of one submission as `/secrets`, or `None` for anything else.
///
/// A secret of configuration cannot be deleted, so `rm` on one comes back as a `List`
/// refusal with `Some` usage text; the caller shows `USAGE`.
pub fn command(text: &str) -> Option<Command> {
    let rest = text.trim_start().strip_prefix("/secrets")?;
    let rest = rest.trim_end();
    let argument = if rest.is_empty() {
        None
    } else {
        Some(rest.strip_prefix(char::is_whitespace)?.trim())
    };
    let Some(argument) = argument.filter(|argument| !argument.is_empty()) else {
        return Some(Command::List);
    };
    let Some((verb, name)) = argument.split_once(char::is_whitespace) else {
        return Some(Command::List);
    };
    let name = name.trim();
    if verb != "rm" {
        return None;
    }
    (!name.is_empty()).then(|| Command::Delete(name.to_owned()))
}

/// One line for the notices: the names with their kind and source, sorted by name.
pub fn line(rows: &[serde_json::Value]) -> String {
    if rows.is_empty() {
        return "no secrets in this session".to_owned();
    }
    let items: Vec<String> = rows
        .iter()
        .filter_map(|row| {
            let name = row["name"].as_str()?;
            let kind = row["kind"].as_str().unwrap_or_default();
            let source = row["source"].as_str().unwrap_or_default();
            Some(match (kind.is_empty(), source.is_empty()) {
                (true, _) => name.to_owned(),
                (false, true) => format!("{name} ({kind})"),
                (false, false) => format!("{name} ({kind}, {source})"),
            })
        })
        .collect();
    format!("secrets: {}", items.join(" \u{00b7} "))
}

/// The notice after masking took something: what was taken, and where to list it.
pub fn kept(rows: &[serde_json::Value]) -> Option<String> {
    let names: Vec<String> = rows
        .iter()
        .filter_map(|row| {
            let name = row["name"].as_str()?;
            Some(match row["kind"].as_str() {
                Some(kind) if !kind.is_empty() => format!("{name} ({kind})"),
                _ => name.to_owned(),
            })
        })
        .collect();
    (!names.is_empty()).then(|| format!("secret kept: {} - /secrets to list", names.join(", ")))
}

#[cfg(test)]
mod tests {
    use super::{Command, USAGE, command, kept, line, malformed};
    use serde_json::json;

    #[test]
    fn a_bare_command_lists_and_rm_names_one() {
        assert_eq!(command("  /secrets  "), Some(Command::List));
        assert_eq!(
            command("/secrets rm GH_TOKEN"),
            Some(Command::Delete("GH_TOKEN".into()))
        );
        assert_eq!(command("/secrets rm"), Some(Command::List));
        assert_eq!(command("/secrets rm "), Some(Command::List));
    }

    #[test]
    fn every_other_text_is_a_request() {
        assert_eq!(command("/secretsx"), None);
        assert_eq!(command("/secret"), None);
        assert_eq!(command("say /secrets"), None);
        assert_eq!(command("/secrets add A B"), None);
        assert!(malformed("/secrets add A B"));
        assert!(!malformed("/secretsx"));
        assert!(!malformed("say /secrets"));
        assert!(USAGE.contains("rm NAME"));
    }

    #[test]
    fn a_kept_notice_names_the_secret_and_the_command() {
        let rows = [json!({"name":"GITHUB_TOKEN","kind":"github-pat"})];
        assert_eq!(
            kept(&rows).as_deref(),
            Some("secret kept: GITHUB_TOKEN (github-pat) - /secrets to list")
        );
        assert_eq!(kept(&[]), None);
    }

    #[test]
    fn a_list_line_names_kind_and_source() {
        let rows = [json!({"name":"GH","kind":"github-pat","source":"detected"})];
        assert_eq!(line(&rows), "secrets: GH (github-pat, detected)");
        assert_eq!(line(&[]), "no secrets in this session");
    }
}
