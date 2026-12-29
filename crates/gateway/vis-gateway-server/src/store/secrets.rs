//! Map the core secret records to the `secret` table on the worker.

use super::{NativeStore, db};
use std::{path::PathBuf, sync::Arc};
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_contract::foreign;
use vis_gateway_core::{
    secrets::{SecretRow, Source},
    store::{Store, StoreFuture},
};

use crate::{
    config::NativeConfigFiles, host::extensions::loose_review::worker::environment::Variables,
};

fn row(s: db::SecretRow) -> SecretRow {
    SecretRow {
        session: s.session,
        name: s.name,
        kind: s.kind,
        source: Source::from_wire(&s.source).unwrap_or(Source::User),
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
        source: s.source.wire().to_owned(),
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
    /// configuration that the session sees. Without the jail nothing is masked, so a
    /// configuration that does not read counts as jailed.
    pub(crate) fn secret_jail(&self, session: String) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            let facts = self.session_scope(session.clone()).await?;
            if facts.is_some_and(|facts| facts.is_member()) {
                return Ok(true);
            }
            let config = self.config_for(Some(session)).await;
            let sandboxes = config.and_then(|(config, _)| config.sandboxes().ok());
            Ok(sandboxes.is_none_or(|sandboxes| sandboxes.session.jail.enabled))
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
                // The project of a member never sets gateway rules.
                .filter(|facts| !facts.is_member())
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
            let facts = self.session_scope(session.clone()).await?;
            // A reference can name a variable of the gateway process. The empty id
            // is the gateway itself; an unknown session gets nothing.
            let is_closed = facts
                .as_ref()
                .map_or(!session.is_empty(), |facts| facts.is_member());
            if is_closed {
                return Ok(Vec::new());
            }
            let root = crate::config::open_root(facts.and_then(|facts| facts.root));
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
            let Variables { environment } = foreign::view(config.raw());
            let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
            let root = root.map(PathBuf::from);
            let rows = crate::host::spawn_blocking(move || {
                super::config_env::rows(&session, &environment, root.as_deref(), now)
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
