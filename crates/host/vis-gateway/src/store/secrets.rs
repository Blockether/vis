//! Map the core secret records to the `secret` table on the worker.

use super::{NativeStore, db};
use vis_core::{
    secrets::{SecretRow, Source},
    store::StoreFuture,
};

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

    /// Forget `name` in `session`, or the global one when `session` is none.
    pub(crate) fn secret_delete(
        &self,
        session: Option<String>,
        name: String,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| w.db.secret_delete(session.as_deref(), &name))
    }
}
