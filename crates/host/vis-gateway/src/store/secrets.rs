//! Map the core secret records to the `secret` table on the worker.

use super::{NativeStore, db};
use std::{path::PathBuf, rc::Rc};
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_core::{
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

fn stored(s: &SecretRow) -> db::SecretRow {
    db::SecretRow {
        session: s.session.clone(),
        name: s.name.clone(),
        kind: s.kind.clone(),
        source: s.source.as_str().to_owned(),
        value: s.value.clone(),
        hosts: s.hosts.clone(),
        created_at: s.created_at,
    }
}

impl NativeStore {
    /// The secrets of `session` and the global ones, with their values open.
    pub(crate) fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        self.call(move |w| {
            let rows = w.db.secret_rows(&session)?;
            Ok(rows.into_iter().map(row).collect())
        })
    }

    /// Store `secret`, replacing the value that its session and name held.
    pub(crate) fn secret_put(&self, secret: SecretRow) -> StoreFuture<'_, ()> {
        self.call(move |w| w.db.secret_put(&stored(&secret)))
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
                Rc::new(NativeConfigFiles::default()),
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
            rows.map_err(|_| vis_core::store::StoreError::Failed)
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
