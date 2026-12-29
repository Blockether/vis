//! The `environment:` references of the configuration as secrets.
//!
//! A reference names where a value comes from instead of spelling it out. Each value of the
//! keychain or of a command, and each `env` or `dotenv` value that is a secret
//! ([`looks_secret`]), becomes a [`SecretRow`] of [`Source::Config`] for the session: the
//! model sees `[secret:NAME]`, a local tool gets the value back, and neither HTTP nor a tool
//! can change the name. The rows are computed on each load and never written to the
//! database; the configuration stays their only owner.
//!
//! A `literal` is no secret: the schema refuses it on secret names.

use vis_gateway_core::secrets::{SecretRow, Source, looks_secret};

use crate::host::environment::Variables;

/// Names that one load reads.
const MAX_ROWS: usize = 256;

/// The configuration secrets of `session` in `variables`.
pub(crate) async fn rows(session: &str, variables: &Variables, now: i64) -> Vec<SecretRow> {
    let values = variables.declared_values(MAX_ROWS).await.into_iter();
    values
        .filter(|(name, value, is_fetched)| *is_fetched || looks_secret(name, value))
        .map(|(name, value, _)| SecretRow {
            session: Some(session.to_owned()),
            name,
            kind: "config".to_owned(),
            source: Source::Config,
            value,
            hosts: None,
            created_at: now,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use std::{fs, path::Path, sync::Arc};

    use serde_json::{Value, json};
    use vis_config::{ConfigPaths, ConfigSources, MemoryConfigFiles};

    use super::{SecretRow, Source};
    use crate::host::environment::Origin;

    const SESSION: &str = "s";

    /// The rows for `config` in the file of the person and `root` as the project.
    async fn rows(config: &Value, root: Option<&Path>) -> Vec<SecretRow> {
        let files = MemoryConfigFiles::default();
        let text = (String::from("/h/config.yml"), config.to_string());
        files.values.lock().text.extend([text]);
        let origin = Origin {
            files: Arc::new(files),
            paths: ConfigPaths {
                home: "/h".into(),
                root: root.map(|root| root.to_str().unwrap().to_owned()),
            },
            sources: ConfigSources::default(),
        };
        super::rows(SESSION, &origin.read(false).await.unwrap(), 7).await
    }

    #[tokio::test]
    async fn a_dotenv_reference_becomes_a_config_secret() {
        let root = std::env::temp_dir().join(format!("vis-config-secrets-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(&root).unwrap();
        fs::write(
            root.join(".env"),
            "OTHER=plain\nAPI_TOKEN=from-dotenv-123\n",
        )
        .unwrap();
        let config = json!({"environment": {
            "API_TOKEN": {"dotenv": "API_TOKEN"}, "MISSING_TOKEN": {"dotenv": "ABSENT"},
        }});
        let found = rows(&config, Some(&root)).await;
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

    #[tokio::test]
    async fn an_env_reference_is_a_secret_only_when_it_looks_like_one() {
        let config = json!({"environment": {"SEARCH_PATH": {"env": "PATH"}}});
        assert!(rows(&config, None).await.is_empty());
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn the_value_of_a_command_is_a_secret_under_each_name() {
        let config = json!({
            "jail": {"enabled": true},
            "environment": {"BUILD": {"command": ["/bin/echo", "made-by-a-command"]}},
        });
        let found = rows(&config, None).await;
        let names: Vec<_> = found.iter().map(|row| (&*row.name, &*row.value)).collect();
        assert_eq!(names, [("BUILD", "made-by-a-command")]);
    }
}
