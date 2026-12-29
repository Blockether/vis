//! The `environment:` references of `vis.yml` as configuration secrets.
//!
//! A reference names where a value comes from instead of spelling it out. Each `env`
//! or `dotenv` reference whose value is a secret ([`looks_secret`]) becomes a
//! [`SecretRow`] of [`Source::Config`] for the session: the model sees
//! `[secret:NAME]`, a local tool gets the value back, and neither HTTP nor a tool can
//! change the name. The rows are computed on each load and never written to the
//! database; `vis.yml` stays their only owner.
//!
//! `keychain` and `command` references are not run here: the gateway resolves no
//! such source for its own processes either, and a project `vis.yml` must not start
//! a program outside the jail. A `literal` is no secret: the schema refuses it on
//! secret names.

use std::{borrow::Cow, collections::BTreeMap, path::Path};

use serde::Deserialize;
use vis_contract::{foreign, open::Object};
use vis_gateway_core::secrets::{SecretRow, Source, looks_secret};

use crate::host::extensions::loose_review::worker::environment::{assignment, read_dotenv};

/// Names that one load reads.
const MAX_ROWS: usize = 256;

/// The configuration secrets of `session` in `declared`, the `environment:` object of
/// the merged configuration. `root` is the project the references read `.env` from.
pub(crate) fn rows(
    session: &str,
    declared: &Object,
    root: Option<&Path>,
    now: i64,
) -> Vec<SecretRow> {
    let mut dotenv = None;
    declared
        .iter()
        .take(MAX_ROWS)
        .filter_map(|(name, entry)| {
            let value = resolve(&foreign::view(entry), root, &mut dotenv)?;
            looks_secret(name, &value).then(|| SecretRow {
                session: Some(session.to_owned()),
                name: name.clone(),
                kind: "config".to_owned(),
                source: Source::Config,
                value,
                hosts: None,
                created_at: now,
            })
        })
        .collect()
}

/// Where a value comes from. Any other source gives no secret.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reference<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    env: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    dotenv: Option<Cow<'a, str>>,
}

/// The value of one `env` or `dotenv` reference, trimmed, or `None`.
fn resolve(
    reference: &Reference<'_>,
    root: Option<&Path>,
    dotenv: &mut Option<BTreeMap<String, String>>,
) -> Option<String> {
    let value = match (&reference.env, &reference.dotenv) {
        (Some(name), _) => host_value(name.trim()),
        (None, Some(name)) => dotenv
            .get_or_insert_with(|| root.map(read_project).unwrap_or_default())
            .get(name.trim())
            .cloned(),
        (None, None) => None,
    }?;
    let value = value.trim();
    (!value.is_empty() && !value.contains('\0')).then(|| value.to_owned())
}

/// A variable of the gateway process, as `{env: NAME}` asks.
fn host_value(name: &str) -> Option<String> {
    (!name.is_empty() && !name.contains(['\0', '=']))
        .then(|| std::env::var(name).ok())
        .flatten()
}

/// The project `.env` names, with the precedence of the manual: `.env` before
/// `.env.local`.
fn read_project(root: &Path) -> BTreeMap<String, String> {
    let mut values = BTreeMap::new();
    for file in [".env.local", ".env"] {
        if let Some(text) = read_dotenv(&root.join(file)) {
            values.extend(text.lines().filter_map(assignment));
        }
    }
    values.retain(|_, value| !value.is_empty());
    values
}

#[cfg(test)]
mod tests {
    use std::fs;

    use serde_json::{Value, json};

    use super::{SecretRow, Source};

    const SESSION: &str = "s";

    fn rows(declared: &Value, root: Option<&std::path::Path>) -> Vec<SecretRow> {
        super::rows(SESSION, declared.as_object().unwrap(), root, 7)
    }

    fn project(tag: &str, text: &str) -> std::path::PathBuf {
        let root =
            std::env::temp_dir().join(format!("vis-config-secrets-{}-{tag}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join(".env"), text).unwrap();
        root
    }

    #[test]
    fn a_dotenv_reference_becomes_a_config_secret() {
        let root = project("dotenv", "OTHER=plain\nAPI_TOKEN=from-dotenv-123\n");
        let declared =
            json!({"API_TOKEN": {"dotenv": "API_TOKEN"}, "MISSING_TOKEN": {"dotenv": "ABSENT"}});
        let found = rows(&declared, Some(&root));
        let _ = fs::remove_dir_all(&root);
        assert_eq!(found.len(), 1);
        let row = found.first().unwrap();
        assert_eq!(
            (row.name.as_str(), row.value.as_str()),
            ("API_TOKEN", "from-dotenv-123")
        );
        assert_eq!((row.source, row.kind.as_str()), (Source::Config, "config"));
        assert_eq!(
            (row.session.as_deref(), row.hosts.clone(), row.created_at),
            (Some(SESSION), None, 7)
        );
        assert!(!format!("{row:?}").contains("from-dotenv"));
    }

    #[test]
    fn an_env_reference_is_a_secret_only_when_it_looks_like_one() {
        let declared = json!({"SEARCH_PATH": {"env": "PATH"}});
        assert!(rows(&declared, None).is_empty());
    }

    #[test]
    fn command_and_keychain_references_never_run() {
        let marker = std::env::temp_dir().join(format!("vis-config-ran-{}", std::process::id()));
        let _ = fs::remove_file(&marker);
        let declared = json!({
            "API_TOKEN": {"command": ["touch", marker.to_string_lossy()]},
            "DB_PASSWORD": {"keychain": "vis-test-item"},
            "VIS_MANAGED": {"literal": "true"},
            "BROKEN": "plain",
        });
        assert!(rows(&declared, None).is_empty());
        assert!(!marker.exists());
    }
}
