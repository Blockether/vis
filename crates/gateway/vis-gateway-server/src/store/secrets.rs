//! Map the core secret records to the `secret` table on the worker.

use super::{NativeStore, db};
use std::{path::PathBuf, sync::Arc};
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_gateway_core::{
    secrets::{SecretRow, Source},
    store::{Store, StoreFuture},
};

use crate::config::NativeConfigFiles;

fn row(s: db::SecretRow) -> SecretRow {
    SecretRow {
        session: s.session,
        name: s.name,
        kind: s.kind,
        source: Source::parse(&s.source).unwrap_or(Source::User),
        value: s.value,
        hosts: s.hosts,
        created_at: s.created_at,
    }
}

fn stored(s: &SecretRow, expires_at: i64) -> db::SecretRow {
    db::SecretRow {
        session: s.session.clone(),
        name: s.name.clone(),
        kind: s.kind.clone(),
        source: s.source.as_str().to_owned(),
        value: s.value.clone(),
        hosts: s.hosts.clone(),
        created_at: s.created_at,
        expires_at,
    }
}

impl NativeStore {
    /// The secrets of `session` and the global ones, with their values open.
    pub(crate) fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        self.read_now(move |r| {
            let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
            let rows = r.db.secret_rows(&session, now)?;
            Ok(rows.into_iter().map(row).collect())
        })
    }

    /// Store `secret`, replacing the value that its session and name held. It lives
    /// for `jail.secrets_retention_days` after it was stored: the shorter of the global
    /// and the project setting, at most 3 days.
    pub(crate) fn secret_put(&self, secret: SecretRow) -> StoreFuture<'_, ()> {
        Box::pin(async move {
            let config = self.config_for(secret.session.clone()).await;
            let lifetime = config.as_ref().map_or(
                vis_gateway_core::secrets::MAX_RETENTION_DAYS * 86_400_000,
                |(config, project)| {
                    let project_raw = config.project_raw();
                    vis_gateway_core::secrets::retention_ms(
                        &config.global_raw(),
                        project.then_some(&project_raw),
                    )
                },
            );
            let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
            let expires_at = now.saturating_add(lifetime);
            self.call(move |w| w.db.secret_put(&stored(&secret, expires_at)))
                .await
        })
    }

    /// Delete expired secrets and rotate the key, see `SecretStore::secret_maintain`.
    pub(crate) fn secret_maintain(&self, now: i64) -> StoreFuture<'_, usize> {
        self.call(move |w| w.db.secret_maintain(now))
    }

    /// Whether the processes of `session` run in the jail: `jail.enabled` of the
    /// configuration that the session sees. Without the jail nothing is masked.
    pub(crate) fn secret_jail(&self, session: String) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            Ok(self
                .config_for(Some(session))
                .await
                .is_some_and(|(config, _)| {
                    config
                        .raw()
                        .get("jail")
                        .and_then(|jail| jail.get("enabled"))
                        .and_then(serde_json::Value::as_bool)
                        == Some(true)
                }))
        })
    }

    /// The configuration that `session` sees, and whether it has a project. A global
    /// secret sees the global configuration only.
    async fn config_for(&self, session: Option<String>) -> Option<(Config, bool)> {
        let root = match session {
            Some(id) => self
                .session_scope(id)
                .await
                .ok()
                .flatten()
                .and_then(|facts| facts.root),
            None => None,
        };
        let project = root.is_some();
        let config = Config::read(
            Arc::new(NativeConfigFiles::default()),
            ConfigPaths {
                home: self.home.to_string_lossy().into_owned(),
                root,
            },
            ConfigSources::default(),
        )
        .await
        .ok()?;
        Some((config, project))
    }

    /// The `environment:` references of `vis.yml` for `session`, resolved now.
    ///
    /// They are configuration secrets: masked as `[secret:NAME]` and closed to HTTP
    /// and the tools. Nothing here reaches the database, so a load recomputes them,
    /// and a project without references gives no rows.
    pub(crate) fn config_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            let root = self
                .session_scope(session.clone())
                .await?
                .and_then(|facts| facts.root);
            let read = Config::read(
                Arc::new(NativeConfigFiles::default()),
                ConfigPaths {
                    home: self.home.to_string_lossy().into_owned(),
                    root: root.clone(),
                },
                ConfigSources::default(),
            );
            let Ok(config) = read.await else {
                return Ok(Vec::new());
            };
            let Some(declared) = config.raw().get("environment").cloned() else {
                return Ok(Vec::new());
            };
            let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
            let root = root.map(PathBuf::from);
            let rows = crate::host::spawn_blocking(move || {
                super::config_env::rows(&session, &declared, root.as_deref(), now)
            })
            .await;
            rows.map_err(|_| vis_gateway_core::store::StoreError::Failed)
        })
    }

    /// Forget `name` in `session`, or the global one when `session` is none.
    pub(crate) fn secret_delete(
        &self,
        session: Option<String>,
        name: String,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.secret_delete(session.as_deref(), &name))
    }
}
