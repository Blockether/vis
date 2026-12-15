//! Secrets that the gateway masks as `[secret:NAME]`. A store keeps each value
//! sealed: only the gateway holds the key, and no answer carries a value.

/// One secret of a session, or of every session when `session` is none.
///
/// The value is plain here because the store seals and opens it; `Debug` keeps it
/// out of logs.
#[derive(Clone, PartialEq, Eq)]
pub struct SecretRow {
    /// `None`: every session.
    pub session: Option<String>,
    pub name: String,
    pub kind: String,
    /// `user`, `detected` or `extension`. Configuration keeps its own secrets.
    pub source: String,
    pub value: String,
    /// The hosts that a call carrying the value may reach. `None`: any host.
    pub hosts: Option<Vec<String>>,
    /// Unix milliseconds.
    pub created_at: i64,
    /// Unix milliseconds. The store deletes the row then and lists it no more.
    pub expires_at: i64,
}

impl std::fmt::Debug for SecretRow {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SecretRow")
            .field("session", &self.session)
            .field("name", &self.name)
            .field("kind", &self.kind)
            .field("source", &self.source)
            .field("hosts", &self.hosts)
            .field("created_at", &self.created_at)
            .field("expires_at", &self.expires_at)
            .finish_non_exhaustive()
    }
}
