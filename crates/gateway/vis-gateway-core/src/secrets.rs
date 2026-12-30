//! The secrets of each session. The gateway keeps their values, masks them as
//! `[secret:NAME]` in text on its way to a model, and puts the values back only into
//! local tool calls. No HTTP answer carries a value: the device token is one shared
//! bearer, so a value read over HTTP would reach every holder of that token.

use std::collections::{BTreeMap, HashMap};
use std::num::NonZeroU64;
use std::sync::atomic::Ordering;

use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    event::{Payload, SecretsStored},
    foreign,
    secrets::SecretInfo,
    sessions::Reach,
};
pub use vis_secrets_masking::TransientMask;
use vis_secrets_masking::{InsertError, Vault, marker_names};

use crate::Gateway;
use crate::store::StoreError;

/// Where masked text came from, and where a secret came from.
pub use vis_contract::{event::SecretsStoredOrigin as Origin, secrets::SecretSource as Source};

/// One secret with its value. Its `Debug` leaves the value out.
#[derive(Clone, PartialEq, Eq)]
pub struct SecretRow {
    /// `None`: every session.
    pub session: Option<String>,
    pub name: String,
    pub kind: String,
    pub source: Source,
    pub value: String,
    /// The hosts that a call carrying the value may reach. `None`: any host.
    pub hosts: Option<Vec<String>>,
    /// Unix milliseconds.
    pub created_at: i64,
}

impl std::fmt::Debug for SecretRow {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SecretRow")
            .field("session", &self.session)
            .field("name", &self.name)
            .field("kind", &self.kind)
            .field("source", &self.source)
            .field("hosts", &self.hosts)
            .finish_non_exhaustive()
    }
}

impl SecretRow {
    /// Everything but the value.
    pub fn info(&self) -> SecretInfo {
        SecretInfo {
            name: self.name.clone(),
            kind: self.kind.clone(),
            source: self.source,
            scope: if self.session.is_some() {
                Reach::Session
            } else {
                Reach::Global
            },
            hosts: self.hosts.clone(),
            created_at: u64::try_from(self.created_at).unwrap_or_default(),
        }
    }
}

/// Why a secret could not be stored, deleted or put back.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SecretError {
    /// The name or the value is not valid.
    Invalid(InsertError),
    /// Configuration holds the name; HTTP and tools cannot change it.
    Config(String),
    /// A call would carry the secret to a host outside its list.
    Host { name: String, host: String },
    /// Text from an untrusted source asked for instructions this turn; secrets
    /// without a host list stay out of tool calls until the turn ends.
    Tainted(String),
    /// The call runs in a process outside the jail, where code could carry the value
    /// anywhere in a form that masking does not know.
    Unjailed(String),
}

impl std::fmt::Display for SecretError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Invalid(e) => e.fmt(f),
            Self::Config(name) => {
                write!(f, "the secret {name} comes from vis.yml; change it there")
            }
            Self::Host { name, host } => {
                write!(f, "the secret {name} may not go to {host}")
            }
            Self::Tainted(name) => write!(
                f,
                "the secret {name} has no host list, and this turn read text that tried to \
                 instruct the model; it stays out of tool calls until the turn ends"
            ),
            Self::Unjailed(name) => write!(
                f,
                "the secret {name} goes only into jailed processes, and the jail of this \
                 session is off"
            ),
        }
    }
}

impl std::error::Error for SecretError {}

/// Where a tool call sends the values that [`Secrets::restore`] puts back.
#[derive(Clone, Copy, Debug)]
pub struct Door<'a> {
    /// The tool, for the audit line, such as `bash`, `mcp:github` or `block`.
    pub tool: &'a str,
    /// The hosts the call reaches when the caller knows them, as for an MCP server
    /// over HTTP. `None`: a process that can reach any host the jail lets it reach.
    pub hosts: Option<&'a [String]>,
}

/// Text with its markers replaced by values.
#[derive(Default)]
pub struct Restored {
    pub text: String,
    /// The secrets put back, sorted and without repeats.
    pub names: Vec<String>,
    /// Secrets with a host list whose markers stay, because the door did not name its
    /// hosts. An MCP call over HTTP can put them back later.
    pub held: Vec<String>,
}

impl std::fmt::Debug for Restored {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Restored")
            .field("names", &self.names)
            .field("held", &self.held)
            .finish_non_exhaustive()
    }
}

/// Masked text and the secrets that masking found in it.
#[derive(Debug, Default)]
pub struct Masked {
    pub text: String,
    /// New secrets, each with `source` [`Source::Detected`]. The caller stores them
    /// and publishes `secrets.stored`.
    pub found: Vec<SecretRow>,
}

#[derive(Default)]
struct Entry {
    vault: Vault,
    rows: BTreeMap<String, SecretRow>,
}

/// The secrets of the loaded sessions. Global secrets are copied into each one.
#[derive(Default)]
pub struct Secrets {
    sessions: HashMap<String, Entry>,
    /// Sessions whose stored rows are in `sessions`. Masking an unloaded session
    /// creates an entry, which must not count as loaded.
    loaded: std::collections::HashSet<String>,
    /// Sessions whose processes run in the jail. Only they get values.
    jailed: std::collections::HashSet<String>,
    /// Sessions of a member. A global secret belongs to the gateway owner.
    own_only: std::collections::HashSet<String>,
    /// Sessions of a member that read their rows again at the next use. Until then the
    /// old values stay hidden in text, but nothing can list or use them. The names are
    /// the secrets that masking found since then: the next read keeps them.
    stale: HashMap<String, std::collections::BTreeSet<String>>,
    globals: Option<BTreeMap<String, SecretRow>>,
    /// The values that a change gave or replaced, by session and name. They stay hidden
    /// until a deletion or a restart: the store can hold them after an error, and a tool
    /// can still print an old one.
    changed: BTreeMap<Key, std::collections::BTreeSet<String>>,
    /// The secrets that a request changes now.
    changing: std::collections::BTreeSet<Key>,
    /// Counts the changes that rows read from the store before them do not have.
    revision: u64,
}

impl std::fmt::Debug for Secrets {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Secrets")
            .field("sessions", &self.sessions.len())
            .finish_non_exhaustive()
    }
}

impl Secrets {
    /// Whether the rows of `session` are loaded.
    pub fn is_loaded(&self, session: &str) -> bool {
        self.loaded.contains(session)
    }

    /// Load `rows`, the global and the session rows of `session`, replacing what the
    /// session held. Rows that fail validation are skipped.
    pub fn load(&mut self, session: &str, mut rows: Vec<SecretRow>) {
        let mut entry = Entry::default();
        let own_only = self.own_only.contains(session);
        // A member's read is not complete. Later changes keep the first complete one.
        if !own_only && self.globals.is_none() {
            let shared = rows.iter().filter(|row| row.session.is_none());
            let shared = shared.map(|row| (row.name.clone(), row.clone()));
            self.globals = Some(shared.collect());
        }
        // A later row wins: the configuration over the session over a global one.
        rows.sort_by_key(|row| match (row.source, &row.session) {
            (Source::Config, _) => 2,
            (_, Some(_)) => 1,
            (_, None) => 0,
        });
        for row in rows {
            if row.session.is_some() || !own_only {
                Self::keep_both(&mut entry, row);
            }
        }
        // Secrets that masking found before the load stay. Rows of an earlier load go.
        let fresh = self.stale.remove(session);
        let found = self.sessions.remove(session).map(|old| old.rows);
        for (name, row) in found.into_iter().flatten() {
            let is_old = fresh.as_ref().is_some_and(|fresh| !fresh.contains(&name));
            let is_closed = is_old || own_only && row.session.is_none();
            if is_closed {
                continue;
            }
            if entry.rows.contains_key(&name) {
                entry.vault.hide(&row.value);
            } else {
                Self::keep(&mut entry, row);
            }
        }
        for ((owner, _), values) in &self.changed {
            if owner.as_deref().map_or(!own_only, |owner| owner == session) {
                values.iter().for_each(|value| entry.vault.hide(value));
            }
        }
        self.sessions.insert(session.to_owned(), entry);
        self.loaded.insert(session.to_owned());
    }

    /// The revision before a read of the store, or `None` when `session` is loaded.
    fn unloaded(&self, session: &str) -> Option<u64> {
        (!self.is_loaded(session)).then_some(self.revision)
    }

    /// Load what the store gave for `session` at `revision`. After a change on another
    /// thread it can be old: then nothing loads and the caller reads again.
    fn load_read(
        &mut self,
        session: &str,
        revision: u64,
        rows: Vec<SecretRow>,
        (jailed, own_only): (bool, bool),
    ) {
        if self.unloaded(session) == Some(revision) {
            if own_only {
                self.own_only.insert(session.to_owned());
            }
            self.load(session, rows);
            self.set_jailed(session, jailed);
        }
    }

    /// Whether `row` can be stored now.
    fn check(&self, row: &SecretRow) -> Result<(), SecretError> {
        if !vis_secrets_masking::is_name(&row.name) {
            return Err(SecretError::Invalid(InsertError::Name));
        }
        if row.value.is_empty() {
            return Err(SecretError::Invalid(InsertError::Empty));
        }
        if row.source != Source::Config && self.is_configured(row.session.as_deref(), &row.name) {
            return Err(SecretError::Config(row.name.clone()));
        }
        Ok(())
    }

    /// Whether the configuration holds `name` in `session`, or in any session.
    fn is_configured(&self, session: Option<&str>, name: &str) -> bool {
        let holds = |entry: &Entry| {
            let row = entry.rows.get(name);
            row.is_some_and(|row| row.source == Source::Config)
        };
        session.map_or_else(
            || self.sessions.values().any(holds),
            |session| self.sessions.get(session).is_some_and(holds),
        )
    }

    /// Hide the value of `row` before the store writes it. The value that is in use now
    /// stays in use until [`Secrets::put`].
    pub fn stage(&mut self, row: &SecretRow) -> Result<(), SecretError> {
        self.check(row)?;
        self.revision = self.revision.wrapping_add(1);
        let own_only = &self.own_only;
        for (session, entry) in &mut self.sessions {
            let is_reached = row
                .session
                .as_ref()
                .map_or(!own_only.contains(session), |owner| owner == session);
            if is_reached {
                entry.vault.hide(&row.value);
            }
        }
        // After a cut-off change the store gives only one of the two values.
        let old = match &row.session {
            Some(session) => self.sessions.get(session).map(|entry| &entry.rows),
            None => self.globals.as_ref(),
        };
        let old = old.and_then(|rows| rows.get(&row.name));
        let old = old.map(|old| old.value.clone());
        let values = self
            .changed
            .entry((row.session.clone(), row.name.clone()))
            .or_default();
        values.insert(row.value.clone());
        values.extend(old);
        Ok(())
    }

    /// Whether `delete` has something to delete.
    pub fn can_delete(&self, session: Option<&str>, name: &str) -> Result<bool, SecretError> {
        if self.is_configured(session, name) {
            return Err(SecretError::Config(name.to_owned()));
        }
        let holds = |entry: &Entry| {
            let row = entry.rows.get(name);
            row.is_some_and(|row| row.session.is_some() == session.is_some())
        };
        let globals = self.globals.as_ref();
        Ok(session.map_or_else(
            || {
                globals.is_some_and(|globals| globals.contains_key(name))
                    || self.sessions.values().any(holds)
            },
            |session| self.sessions.get(session).is_some_and(holds),
        ))
    }

    /// Store `row`: in its session, or in every loaded session when it is global.
    /// Configuration rows can only be replaced by configuration rows.
    pub fn put(&mut self, row: SecretRow) -> Result<(), SecretError> {
        self.revision = self.revision.wrapping_add(1);
        self.check(&row)?;
        if let Some(s) = row.session.clone() {
            let is_stale = self.stale.contains_key(&s);
            let entry = self.sessions.entry(s).or_default();
            if is_stale {
                Self::retire(entry, &row.name);
            }
            Self::keep_both(entry, row);
            return Ok(());
        }
        for (session, entry) in &mut self.sessions {
            // A session that is not loaded reads its global rows later.
            if self.own_only.contains(session) {
                continue;
            }
            if !self.loaded.contains(session) {
                entry.vault.hide(&row.value);
                continue;
            }
            // A session secret of the same name wins over a global one.
            let held = entry.rows.get(&row.name);
            if held.is_some_and(|held| held.session.is_some()) {
                entry.vault.hide(&row.value);
            } else {
                Self::keep_both(entry, row.clone());
            }
        }
        // Without a complete read the next one brings this row too.
        if let Some(globals) = &mut self.globals {
            globals.insert(row.name.clone(), row);
        }
        Ok(())
    }

    /// Delete a row of `session` that waits for the next read. Its value stays hidden.
    fn retire_stale(&mut self, session: &str, name: &str) -> bool {
        let entry = self.sessions.get_mut(session).filter(|entry| {
            let row = entry.rows.get(name);
            row.is_some_and(|r| r.source != Source::Config && r.session.is_some())
        });
        let Some((entry, fresh)) = entry.zip(self.stale.get_mut(session)) else {
            return false;
        };
        fresh.remove(name);
        Self::retire(entry, name);
        true
    }

    /// Forget `name` in `session`, or everywhere when `session` is `None`. Returns
    /// whether a row went. Configuration rows stay.
    pub fn delete(&mut self, session: Option<&str>, name: &str) -> Result<bool, SecretError> {
        self.revision = self.revision.wrapping_add(1);
        if self.is_configured(session, name) {
            return Err(SecretError::Config(name.to_owned()));
        }
        self.changed
            .remove(&(session.map(str::to_owned), name.to_owned()));
        let mut gone = false;
        let mut forget = |entry: &mut Entry, global: bool| {
            let row = entry.rows.get(name);
            if row.is_some_and(|row| row.session.is_none() == global) {
                entry.rows.remove(name);
                entry.vault.remove(name);
                gone = true;
            }
        };
        if let Some(s) = session {
            if self.retire_stale(s, name) {
                return Ok(true);
            }
            let Some(entry) = self.sessions.get_mut(s) else {
                return Ok(false);
            };
            forget(entry, false);
            // The global secret of that name is in use again.
            let globals = self.globals.as_ref().filter(|_| gone);
            let global = globals.and_then(|globals| globals.get(name));
            if let Some(row) = global.filter(|_| !self.own_only.contains(s)) {
                Self::keep(entry, row.clone());
            }
            return Ok(gone);
        }
        for entry in self.sessions.values_mut() {
            forget(entry, true);
        }
        let global = self
            .globals
            .as_mut()
            .is_some_and(|globals| globals.remove(name).is_some());
        Ok(gone || global)
    }

    /// Drop the values of every session, so the next use reads the store and the
    /// jail setting again.
    pub fn reset(&mut self) {
        self.revision = self.revision.wrapping_add(1);
        self.globals = None;
        self.loaded.clear();
        // A member always runs jailed, so its old values stay hidden until the next read.
        let members = &self.own_only;
        self.sessions.retain(|session, _| members.contains(session));
        self.jailed.retain(|session| members.contains(session));
        for session in self.sessions.keys() {
            self.stale.entry(session.clone()).or_default();
        }
    }

    /// Drop a session, for example after it was deleted.
    pub fn unload(&mut self, session: &str) {
        self.revision = self.revision.wrapping_add(1);
        self.sessions.remove(session);
        self.loaded.remove(session);
        self.jailed.remove(session);
        self.own_only.remove(session);
        self.stale.remove(session);
        self.changed
            .retain(|(owner, _), _| owner.as_deref() != Some(session));
    }

    /// Read the secrets of a member's session again at the next use. It stays jailed,
    /// and the old values stay hidden when that read fails.
    pub fn refresh_jailed(&mut self, session: &str) {
        self.revision = self.revision.wrapping_add(1);
        self.loaded.remove(session);
        self.own_only.insert(session.to_owned());
        if self.sessions.contains_key(session) {
            self.stale.entry(session.to_owned()).or_default();
        }
        self.set_jailed(session, true);
    }

    /// The entry of `session`, unless its rows wait for the next read.
    fn usable(&self, session: &str) -> Option<&Entry> {
        self.sessions
            .get(session)
            .filter(|_| !self.stale.contains_key(session))
    }

    /// Record whether the processes of `session` run in the jail.
    pub fn set_jailed(&mut self, session: &str, on: bool) {
        if on {
            self.jailed.insert(session.to_owned());
        } else {
            self.jailed.remove(session);
        }
    }

    /// Whether the processes of `session` run in the jail.
    pub fn is_jailed(&self, session: &str) -> bool {
        self.jailed.contains(session)
    }

    /// Whether text of `session` is masked. The setting `redact` belongs to the owner,
    /// so it does not open the session of a member.
    pub fn masks(&self, session: &str, redact: bool) -> bool {
        self.is_jailed(session) && (redact || self.own_only.contains(session))
    }

    /// Counts the changes. The same number means the same secrets.
    pub fn revision(&self) -> u64 {
        self.revision
    }

    /// The secrets of `session` without their values, sorted by name.
    pub fn list(&self, session: &str) -> Vec<SecretInfo> {
        self.usable(session)
            .map(|e| e.rows.values().map(SecretRow::info).collect())
            .unwrap_or_default()
    }

    /// The value of `name` in `session`, for a local tool call only.
    pub fn value(&self, session: &str, name: &str) -> Option<&str> {
        self.usable(session)?.vault.value(name)
    }

    /// Mask raw text of `session`: known values and new findings become markers, and
    /// literal `[secret:` is escaped so a tool cannot forge a marker.
    pub fn mask(&mut self, session: &str, text: &str, now: i64) -> Masked {
        self.masked(session, text, now, true)
    }

    /// Mask text that was masked before, keeping its markers: the last pass before a
    /// request leaves for the provider.
    pub fn guard(&mut self, session: &str, text: &str, now: i64) -> Masked {
        self.masked(session, text, now, false)
    }

    /// Mask Space text in isolation, regardless of the owner's masking setting.
    /// Copy even retired values: they must stay covered without being restorable.
    pub fn transient_mask(&self, session: &str) -> TransientMask {
        self.sessions
            .get(session)
            .map_or_else(Vault::transient_empty, |entry| entry.vault.transient())
    }

    /// Names what [`Secrets::guard`] hides now in `session`, as [`Vault::stamp`].
    pub fn stamp(&self, session: &str) -> Option<NonZeroU64> {
        self.sessions.get(session).map(|entry| entry.vault.stamp())
    }

    /// Hide the known values of `session` in masked text. It finds no new secret.
    pub fn cover_known(&mut self, session: &str, text: &str) -> String {
        let entry = self.sessions.entry(session.to_owned()).or_default();
        entry.vault.cover_known(text)
    }

    fn masked(&mut self, session: &str, text: &str, now: i64, escape: bool) -> Masked {
        let entry = self.sessions.entry(session.to_owned()).or_default();
        let text = if escape {
            entry.vault.mask(text)
        } else {
            entry.vault.guard(text)
        };
        let mut found = Vec::new();
        for f in entry.vault.take_found() {
            let Some(value) = entry.vault.value(&f.name).map(str::to_owned) else {
                continue;
            };
            let row = SecretRow {
                session: Some(session.to_owned()),
                name: f.name,
                kind: f.kind.to_owned(),
                source: Source::Detected,
                value,
                hosts: None,
                created_at: now,
            };
            if let Some(fresh) = self.stale.get_mut(session) {
                fresh.insert(row.name.clone());
            }
            entry.rows.insert(row.name.clone(), row.clone());
            found.push(row);
        }
        // A request that was masked before knows nothing of these.
        if !found.is_empty() {
            self.revision = self.revision.wrapping_add(1);
        }
        Masked { text, found }
    }

    /// Put the values of the markers in `text` back for a call through `door`.
    ///
    /// A secret with a host list goes only to those hosts: with known door hosts each
    /// must be in the list; without them its marker stays in the text, named in `held`,
    /// for a later door that knows its hosts. When `tainted`, secrets without a host
    /// list stay out. A door without hosts is a local process: it gets values only
    /// when the session runs in the jail. Any refusal refuses the whole call. A marker
    /// of a name this session does not have stays as text: it carries no value.
    pub fn restore(
        &self,
        session: &str,
        text: &str,
        door: Door<'_>,
        tainted: bool,
    ) -> Result<Restored, SecretError> {
        let mut names: Vec<String> = marker_names(text).into_iter().map(str::to_owned).collect();
        names.sort_unstable();
        names.dedup();
        let entry = self.usable(session);
        let mut out = text.to_owned();
        let mut restored = Restored::default();
        for name in names {
            let Some(row) = entry.and_then(|e| e.rows.get(&name)) else {
                continue;
            };
            if door.hosts.is_none() && !self.jailed.contains(session) {
                return Err(SecretError::Unjailed(name));
            }
            if admit(&name, row.hosts.as_deref(), door.hosts, tainted)? {
                out = out.replace(&vis_secrets_masking::marker(&name), &row.value);
                restored.names.push(name);
            } else {
                restored.held.push(name);
            }
        }
        restored.text = out;
        Ok(restored)
    }

    /// Take the row `name` away but keep its value hidden in text until the next read.
    fn retire(entry: &mut Entry, name: &str) {
        entry.rows.remove(name);
        // It gets no other name: text of the model can hold the marker of any name.
        if let Some(value) = entry.vault.remove(name) {
            entry.vault.hide(&value);
        }
    }

    /// Keep `row`. Another value that its name held stays hidden.
    fn keep_both(entry: &mut Entry, row: SecretRow) {
        let old = entry.rows.get(&row.name);
        let old = old.filter(|old| old.value != row.value);
        let old = old.map(|old| old.value.clone());
        Self::keep(entry, row);
        if let Some(old) = old {
            entry.vault.hide(&old);
        }
    }

    fn keep(entry: &mut Entry, row: SecretRow) {
        if entry.vault.insert(&row.name, &row.value).is_ok() {
            entry.rows.insert(row.name.clone(), row);
        }
    }
}

/// Whether a configured value is a secret: its name ends in a secret word, as the
/// configuration schema reads it (`*_KEY`, `*_TOKEN`, `*_SECRET`, `*_PASSWORD`,
/// `*_PASSPHRASE`, `*_CREDENTIAL(S)`), or the detector finds a secret in `NAME=value`.
pub fn looks_secret(name: &str, value: &str) -> bool {
    let upper = name.to_ascii_uppercase();
    let word = upper.rsplit('_').next().unwrap_or(&upper);
    matches!(
        word,
        "KEY" | "TOKEN" | "SECRET" | "PASSWORD" | "PASSPHRASE" | "CREDENTIAL" | "CREDENTIALS"
    ) || !vis_secrets_masking::scan(&format!("{name}={value}")).is_empty()
}

/// The settings of a configuration layer for secrets.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Layer {
    #[serde(deserialize_with = "foreign::object")]
    jail: Jail,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Jail {
    #[serde(deserialize_with = "foreign::flag")]
    secrets_redact: Option<bool>,
    #[serde(deserialize_with = "foreign::integer")]
    secrets_retention_days: Option<i64>,
}

fn jail(layer: &Value) -> Jail {
    foreign::view::<Layer>(layer).jail
}

/// `jail.secrets_redact` of the global configuration layer: on unless it is `false`.
pub fn redact_setting(global: &Value) -> bool {
    jail(global).secrets_redact.unwrap_or(true)
}

/// The longest time the gateway keeps a stored secret: 3 days.
pub const MAX_RETENTION_DAYS: i64 = 3;

/// The days that `jail.secrets_retention_days` of `layer` asks for, within 1..=3.
fn retention_days(layer: &Value) -> i64 {
    let days = jail(layer).secrets_retention_days;
    days.map_or(MAX_RETENTION_DAYS, |days| days.clamp(1, MAX_RETENTION_DAYS))
}

/// How long a secret lives, in milliseconds: the shorter of the global and the
/// project setting. A global secret takes the global setting only.
pub fn retention_ms(global: &Value, project: Option<&Value>) -> i64 {
    let days = project.map_or(retention_days(global), |p| {
        retention_days(global).min(retention_days(p))
    });
    days.saturating_mul(86_400_000)
}

/// Whether a door may carry the secret `name` with the host list `allowed`: `Ok(false)`
/// keeps its marker, because the door did not name the hosts it reaches.
fn admit(
    name: &str,
    allowed: Option<&[String]>,
    door: Option<&[String]>,
    tainted: bool,
) -> Result<bool, SecretError> {
    match (allowed, door) {
        (None, _) if tainted => Err(SecretError::Tainted(name.to_owned())),
        (None, _) => Ok(true),
        (Some(_), None) => Ok(false),
        (Some(allowed), Some(hosts)) => {
            hosts
                .iter()
                .find(|h| !host_in(allowed, h))
                .map_or(Ok(true), |host| {
                    Err(SecretError::Host {
                        name: name.to_owned(),
                        host: host.clone(),
                    })
                })
        }
    }
}

/// Whether `host` matches an entry of `allowed`: the same name without case, or a
/// subdomain of an entry written as `.example.com`.
fn host_in(allowed: &[String], host: &str) -> bool {
    let host = host.trim_end_matches('.').to_ascii_lowercase();
    allowed.iter().any(|a| {
        let a = a.trim_end_matches('.').to_ascii_lowercase();
        a.strip_prefix('.').map_or(host == a, |domain| {
            host == domain || host.ends_with(&format!(".{domain}"))
        })
    })
}

/// A session, or none for a global secret, and a name.
type Key = (Option<String>, String);

/// One secret that a request changes.
pub(crate) struct Change<'a> {
    gateway: &'a Gateway,
    key: Key,
    is_open: bool,
}

impl Change<'_> {
    /// The store has answered.
    pub(crate) fn answered(&mut self) {
        self.is_open = false;
    }

    /// Repeat in memory what the store did. When the memory refuses, for example because
    /// a configuration arrived meanwhile, the next use reads the store again.
    pub(crate) fn repeat<T>(
        &self,
        work: impl FnOnce(&mut Secrets) -> Result<T, SecretError>,
    ) -> Result<T, SecretError> {
        let mut secrets = self.gateway.secrets.lock();
        let result = work(&mut secrets);
        if result.is_err() {
            secrets.reset();
        }
        result
    }
}

impl Drop for Change<'_> {
    fn drop(&mut self) {
        let mut secrets = self.gateway.secrets.lock();
        secrets.changing.remove(&self.key);
        // The request was cut off, so only the store knows the result.
        if self.is_open {
            secrets.reset();
        }
    }
}

impl Gateway {
    /// The secrets of the loaded sessions.
    pub fn secrets(&self) -> &vis_codec::lock::Lock<Secrets> {
        &self.secrets
    }

    /// Hold the secret `name` for one change, or `None` while another request changes it.
    /// The store and the memory then see all changes in one order.
    pub(crate) fn secret_change(&self, session: Option<&str>, name: &str) -> Option<Change<'_>> {
        let key = (session.map(str::to_owned), name.to_owned());
        let is_free = self.secrets.lock().changing.insert(key.clone());
        is_free.then(|| Change {
            gateway: self,
            key,
            is_open: true,
        })
    }

    /// Whether text on its way to a model is masked: `jail.secrets_redact`, on by default.
    pub fn secrets_redact(&self) -> bool {
        self.secrets_redact.load(Ordering::SeqCst)
    }

    /// Set `jail.secrets_redact` from the global configuration layer.
    pub fn set_secrets_redact(&self, on: bool) {
        self.secrets_redact.store(on, Ordering::SeqCst);
    }

    /// Mask `text` of `session` on its way to the model. New secrets are stored and
    /// announced as `secrets.stored`. Without the jail, or with `jail.secrets_redact`
    /// off for a session of the owner, `text` stays: masking guards only what a jail
    /// keeps in.
    pub async fn secrets_mask(
        &self,
        session: &str,
        text: &str,
        origin: Origin,
    ) -> Result<String, StoreError> {
        let now = i64::try_from(self.ports().clock.wall_ms()).unwrap_or(i64::MAX);
        let masked = self
            .with_secrets(session, |secrets| {
                secrets
                    .masks(session, self.secrets_redact())
                    .then(|| secrets.mask(session, text, now))
            })
            .await?;
        let Some(masked) = masked else {
            return Ok(text.to_owned());
        };
        self.secrets_announce(session, masked.found, origin).await?;
        Ok(masked.text)
    }

    /// Mask Space text without storing findings or publishing secret notices.
    pub async fn secrets_mask_shared(
        &self,
        session: &str,
        text: &str,
    ) -> Result<String, StoreError> {
        let mut mask = self
            .with_secrets(session, |secrets| secrets.transient_mask(session))
            .await?;
        Ok(mask.mask(text))
    }

    /// Store new secrets and publish `secrets.stored` for them.
    pub async fn secrets_announce(
        &self,
        session: &str,
        found: Vec<SecretRow>,
        origin: Origin,
    ) -> Result<(), StoreError> {
        if found.is_empty() {
            return Ok(());
        }
        let secrets = found.iter().map(SecretRow::info).collect();
        for row in found {
            self.services().store.secret_put(row.clone()).await?;
            // A reset during the write emptied the memory and can have read the old rows.
            drop(self.secrets.lock().put(row));
        }
        // The sequencer of the turn events gives the number. A number taken beside it makes a
        // turn event fail.
        let notice = self.services().events.publish_view(
            Some(session),
            self.ports().clock.wall_ms(),
            Payload::SecretsStored(SecretsStored { secrets, origin }),
            true,
        );
        // The secret is stored; a lost notice only hides it from the client list.
        drop(notice.await);
        Ok(())
    }

    /// Delete expired secrets and move the rest to a new key when the old one is two
    /// days old. When a secret went, every session reads its secrets again.
    pub async fn secrets_maintain(&self) -> Result<usize, StoreError> {
        let now = i64::try_from(self.ports().clock.wall_ms()).unwrap_or(i64::MAX);
        let gone = self.services().store.secret_maintain(now).await?;
        if gone > 0 {
            self.secrets.lock().reset();
        }
        Ok(gone)
    }

    /// Run `work` while the secrets of `session` are loaded. A reset can empty them
    /// between `secrets_load` and a later lock; then a jailed session looks like one
    /// without a jail.
    pub async fn with_secrets<T>(
        &self,
        session: &str,
        work: impl FnOnce(&mut Secrets) -> T,
    ) -> Result<T, StoreError> {
        loop {
            self.secrets_load(session).await?;
            let mut secrets = self.secrets.lock();
            if secrets.is_loaded(session) {
                return Ok(work(&mut secrets));
            }
        }
    }

    /// Load the stored secrets of `session`, and whether it runs jailed, unless they
    /// are loaded. Later calls read only memory.
    pub async fn secrets_load(&self, session: &str) -> Result<(), StoreError> {
        let store = &self.services().store;
        loop {
            let Some(revision) = self.secrets.lock().unloaded(session) else {
                return Ok(());
            };
            let facts = store.session_scope(session.to_owned()).await?;
            let own_only = facts.as_ref().is_none_or(|facts| facts.is_member());
            // A member always runs jailed, also when the setting cannot be read.
            let jailed = facts.is_some_and(|facts| facts.is_member())
                || store.secret_jail(session.to_owned()).await?;
            let rows = store.secret_rows(session.to_owned()).await?;
            let mut secrets = self.secrets.lock();
            secrets.load_read(session, revision, rows, (jailed, own_only));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Door, SecretError, SecretRow, Secrets, Source};

    fn row(session: Option<&str>, name: &str, value: &str, hosts: Option<&[&str]>) -> SecretRow {
        SecretRow {
            session: session.map(str::to_owned),
            name: name.to_owned(),
            kind: "password".to_owned(),
            source: Source::User,
            value: value.to_owned(),
            hosts: hosts.map(|h| h.iter().map(|s| (*s).to_owned()).collect()),
            created_at: 1,
        }
    }

    const ANY: Door<'static> = Door {
        tool: "bash",
        hosts: None,
    };

    #[test]
    fn masks_and_restores_a_stored_value() {
        let mut s = Secrets::default();
        s.load(
            "a",
            vec![row(Some("a"), "DB_PASSWORD", "hunter2-long-value", None)],
        );
        s.set_jailed("a", true);
        let masked = s.mask("a", "pw is hunter2-long-value", 1);
        assert_eq!(masked.text, "pw is [secret:DB_PASSWORD]");
        assert!(masked.found.is_empty());
        let back = s.restore("a", &masked.text, ANY, false).unwrap();
        assert_eq!(back.text, "pw is hunter2-long-value");
        assert_eq!(back.names, vec!["DB_PASSWORD".to_owned()]);
        assert!(back.held.is_empty());
    }

    #[test]
    fn detected_secrets_come_back_as_rows() {
        let mut s = Secrets::default();
        s.load("a", Vec::new());
        s.set_jailed("a", true);
        let token = format!("ghp_{}", "aB3dE5fG7hJ9kL1mN3pQ5rS7tU9vW1xY3z5A");
        let masked = s.mask("a", &format!("GITHUB_TOKEN={token}"), 7);
        assert_eq!(masked.text, "GITHUB_TOKEN=[secret:GITHUB_TOKEN]");
        let found = masked.found.first().unwrap();
        assert_eq!((found.source, found.created_at), (Source::Detected, 7));
        assert_eq!(s.list("a").len(), 1);
        assert!(!format!("{found:?}").contains("ghp_"));
    }

    #[test]
    fn host_lists_hold() {
        let mut s = Secrets::default();
        s.load(
            "a",
            vec![row(
                Some("a"),
                "GH",
                "ghp-value-123456",
                Some(&[".github.com"]),
            )],
        );
        s.set_jailed("a", true);
        let good = ["api.github.com".to_owned()];
        let bad = ["evil.example".to_owned()];
        let door = |hosts| Door {
            tool: "mcp:x",
            hosts,
        };
        assert!(
            s.restore("a", "[secret:GH]", door(Some(&good)), false)
                .is_ok()
        );
        assert_eq!(
            s.restore("a", "[secret:GH]", door(Some(&bad)), false)
                .unwrap_err(),
            SecretError::Host {
                name: "GH".into(),
                host: "evil.example".into()
            }
        );
        let held = s.restore("a", "[secret:GH]", ANY, true).unwrap();
        assert_eq!(held.text, "[secret:GH]");
        assert_eq!(held.held, vec!["GH".to_owned()]);
    }

    #[test]
    fn taint_blocks_secrets_without_hosts() {
        let mut s = Secrets::default();
        s.load("a", vec![row(Some("a"), "PW", "long-password-1", None)]);
        s.set_jailed("a", true);
        assert_eq!(
            s.restore("a", "x [secret:PW]", ANY, true).unwrap_err(),
            SecretError::Tainted("PW".into())
        );
        let unknown = s.restore("a", "[secret:NOPE]", ANY, false).unwrap();
        assert_eq!(unknown.text, "[secret:NOPE]");
        assert!(unknown.names.is_empty() && unknown.held.is_empty());
    }

    #[test]
    fn config_rows_stay_and_globals_reach_every_session() {
        let mut s = Secrets::default();
        let mut cfg = row(Some("a"), "API_KEY", "config-value-1234", None);
        cfg.source = Source::Config;
        s.load("a", vec![cfg]);
        s.set_jailed("a", true);
        s.load("b", Vec::new());
        let err = s
            .put(row(Some("a"), "API_KEY", "other-value-12345", None))
            .unwrap_err();
        assert_eq!(err, SecretError::Config("API_KEY".into()));
        assert_eq!(
            s.delete(Some("a"), "API_KEY"),
            Err(SecretError::Config("API_KEY".into()))
        );
        s.put(row(None, "SHARED", "shared-value-1234", None))
            .unwrap();
        assert_eq!(s.mask("b", "shared-value-1234", 1).text, "[secret:SHARED]");
        assert_eq!(s.delete(None, "SHARED"), Ok(true));
        assert_eq!(
            s.mask("b", "shared-value-1234", 1).text,
            "shared-value-1234"
        );
    }

    #[test]
    fn a_member_keeps_masking_until_the_next_read() {
        for refresh in [
            (|s: &mut Secrets| s.refresh_jailed("m")) as fn(&mut Secrets),
            |s| s.reset(),
        ] {
            let mut s = Secrets::default();
            let rows = vec![row(Some("m"), "PW", "long-password-1", None)];
            let revision = s.unloaded("m").unwrap();
            s.load_read("m", revision, rows, (true, true));
            refresh(&mut s);
            assert!(!s.is_loaded("m") && s.is_jailed("m"));
            // The old value stays hidden, but nothing can use it.
            assert_eq!(s.mask("m", "long-password-1", 1).text, "[secret:PW]");
            assert_eq!(s.value("m", "PW"), None);
            assert!(s.list("m").is_empty());
            let kept = s.restore("m", "[secret:PW]", ANY, false).unwrap();
            assert_eq!(kept.text, "[secret:PW]");
            // An expired secret is gone after the read.
            let revision = s.unloaded("m").unwrap();
            s.load_read("m", revision, Vec::new(), (true, true));
            assert_eq!(s.mask("m", "long-password-1", 1).text, "long-password-1");
        }
    }

    #[test]
    fn changes_before_the_next_read_of_a_member_uncover_nothing() {
        let mut s = Secrets::default();
        let old = |name, value| row(Some("m"), name, value, None);
        let rows = vec![old("PW", "long-password-1"), old("KEY", "long-password-2")];
        let revision = s.unloaded("m").unwrap();
        s.load_read("m", revision, rows, (true, true));
        s.refresh_jailed("m");
        let token = format!("ghp_{}", "aB3dE5fG7hJ9kL1mN3pQ5rS7tU9vW1xY3z5A");
        assert_eq!(s.mask("m", &token, 1).found.len(), 1);
        s.put(old("PW", "long-password-3")).unwrap();
        assert!(s.delete(Some("m"), "KEY").unwrap());
        assert!(!s.delete(Some("m"), "KEY").unwrap());
        // A new secret can have the name that hides an old value.
        for n in 1..4 {
            let value = format!("long-password-new-{n}");
            let name = format!("OLD_SECRET_{n}");
            s.put(row(Some("m"), &name, &value, None)).unwrap();
        }
        // A second refresh, as after a failed read, forgets nothing either.
        s.refresh_jailed("m");
        s.reset();
        for value in [
            "long-password-1",
            "long-password-2",
            "long-password-3",
            &token,
        ] {
            assert!(!s.mask("m", value, 1).text.contains(value), "{value}");
        }
        assert!(s.list("m").is_empty());
        // The read brings the stored rows. The found value stays, the old ones go.
        let revision = s.unloaded("m").unwrap();
        s.load_read(
            "m",
            revision,
            vec![old("PW", "long-password-3")],
            (true, true),
        );
        for value in ["long-password-3", &token] {
            assert!(!s.mask("m", value, 1).text.contains(value), "{value}");
        }
        assert_eq!(s.value("m", "PW"), Some("long-password-3"));
        assert_eq!(s.list("m").len(), 2);
        assert_eq!(s.mask("m", "long-password-2", 1).text, "long-password-2");
    }

    #[test]
    fn masking_before_the_load_keeps_the_session_unloaded() {
        let mut s = Secrets::default();
        s.mask("a", "nothing here", 1);
        assert!(!s.is_loaded("a"));
        s.load("a", vec![row(Some("a"), "PW", "long-password-1", None)]);
        s.set_jailed("a", true);
        assert!(s.is_loaded("a"));
        assert_eq!(s.mask("a", "long-password-1", 1).text, "[secret:PW]");
    }

    #[test]
    fn configured_values_are_secrets_by_name_or_by_shape() {
        use super::looks_secret;
        assert!(looks_secret("API_TOKEN", "short-1"));
        assert!(looks_secret("db_password", "x"));
        let pat = format!("ghp_{}", "aB3dE5fG7hJ9kL1mN3pQ5rS7tU9vW1xY3z5A");
        assert!(looks_secret("UPSTREAM", &pat));
        assert!(!looks_secret("PATH", "/usr/local/bin:/usr/bin:/bin"));
        assert!(!looks_secret("JAVA_HOME", "/opt/java"));
        assert!(!looks_secret("MONKEY", "banana"));
    }

    #[test]
    fn forged_markers_are_escaped() {
        let mut s = Secrets::default();
        s.load("a", vec![row(Some("a"), "PW", "long-password-1", None)]);
        s.set_jailed("a", true);
        assert_eq!(s.mask("a", "say [secret:PW]", 1).text, "say [secret\\:PW]");
    }

    #[test]
    fn retention_is_the_shorter_setting_and_at_most_three_days() {
        use serde_json::json;
        let day = 86_400_000;
        let none = json!({});
        assert_eq!(super::retention_ms(&none, None), 3 * day);
        let one = json!({"jail": {"secrets_retention_days": 1}});
        let ten = json!({"jail": {"secrets_retention_days": 10}});
        assert_eq!(super::retention_ms(&ten, None), 3 * day);
        assert_eq!(super::retention_ms(&none, Some(&one)), day);
        assert_eq!(super::retention_ms(&one, Some(&ten)), day);
    }

    #[test]
    fn values_go_only_into_jailed_processes() {
        let mut s = Secrets::default();
        s.load("a", vec![row(Some("a"), "PW", "long-password-1", None)]);
        let marker = vis_secrets_masking::marker("PW");
        assert_eq!(
            s.restore("a", &marker, ANY, false).unwrap_err(),
            SecretError::Unjailed("PW".into())
        );
        s.set_jailed("a", true);
        assert_eq!(
            s.restore("a", &marker, ANY, false).unwrap().text,
            "long-password-1"
        );
        s.unload("a");
        assert!(!s.is_jailed("a"));
    }
}
