//! Package versions, selections and grants. File and worker actions are host-owned.

use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum Scope {
    Global,
    Project(String),
}

#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct Key {
    pub scope: Scope,
    pub runtime: String,
    pub name: String,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Source {
    Local(String),
    Git {
        repository: String,
        folder: String,
        revision: String,
    },
    Archive {
        url: String,
        digest: String,
    },
}

impl Source {
    fn same_location(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Local(a), Self::Local(b)) => a == b,
            (
                Self::Git {
                    repository: a,
                    folder: f,
                    ..
                },
                Self::Git {
                    repository: b,
                    folder: g,
                    ..
                },
            ) => a == b && f == g,
            (Self::Archive { url: a, .. }, Self::Archive { url: b, .. }) => a == b,
            _ => false,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Contributions {
    pub tools: Vec<Value>,
    pub commands: Vec<Value>,
    pub prompts: Vec<Value>,
    pub surfaces: Vec<Value>,
    pub keybindings: Vec<Value>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Revision {
    pub version: String,
    pub source: Source,
    /// A SHA-256 digest of the installed tree, provided by the installer.
    pub digest: String,
    pub requested_grants: BTreeSet<String>,
    pub contributes: Contributions,
}

/// The host verifies a separate approval receipt before it returns grants.
/// The result is bound to the exact package key and snapshot digest.
pub trait Approvals: Send + Sync {
    fn grants(&self, key: &Key, revision: &Revision) -> Option<BTreeSet<String>>;
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Change {
    Install,
    Sync,
    Update,
    Rollback,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Refusal {
    Invalid,
    Approval,
    Stale,
    SourceChanged,
    Immutable,
    Unmanaged,
    VersionDirection,
}

#[derive(Clone, Debug, Default)]
struct Slot {
    versions: BTreeMap<String, Revision>,
    current: Option<String>,
    sync: Option<String>,
}

#[derive(Clone, Debug, Default)]
pub struct Registry(BTreeMap<Key, Slot>);

impl Registry {
    pub fn versions(&self, key: &Key) -> impl Iterator<Item = &Revision> {
        self.0
            .get(key)
            .into_iter()
            .flat_map(|slot| slot.versions.values())
    }

    pub fn active(&self, key: &Key) -> Option<&Revision> {
        let slot = self.0.get(key)?;
        slot.versions.get(slot.current.as_ref()?)
    }

    pub fn managed(&self, key: &Key) -> bool {
        self.0
            .get(key)
            .is_some_and(|s| s.current.is_some() && s.current == s.sync)
    }

    pub fn list(&self) -> impl Iterator<Item = (&Key, &Revision)> {
        self.0
            .keys()
            .filter_map(|key| self.active(key).map(|rev| (key, rev)))
    }

    /// Confirm the current selection again after preparation. Every refusal
    /// leaves the old pointer and immutable revision map unchanged.
    pub fn select(
        &mut self,
        key: Key,
        revision: Revision,
        change: Change,
        expected: Option<&str>,
        approvals: &dyn Approvals,
    ) -> Result<(), Refusal> {
        let next = version_key(&revision.version).ok_or(Refusal::Invalid)?;
        if !runtime_id(&key.runtime) || !package_name(&key.name) || !digest(&revision.digest) {
            return Err(Refusal::Invalid);
        }
        if approvals.grants(&key, &revision).is_none() {
            return Err(Refusal::Approval);
        }
        let current = self.active(&key);
        if current.map(|r| r.version.as_str()) != expected {
            return Err(Refusal::Stale);
        }
        if self
            .0
            .get(&key)
            .and_then(|s| s.versions.get(&revision.version))
            .is_some_and(|r| r != &revision)
        {
            return Err(Refusal::Immutable);
        }
        if let Some(current) = current {
            if !revision.source.same_location(&current.source) {
                return Err(Refusal::SourceChanged);
            }
            if change == Change::Sync && !self.managed(&key) && current != &revision {
                return Err(Refusal::Unmanaged);
            }
            let old = version_key(&current.version).ok_or(Refusal::Invalid)?;
            if (change == Change::Update && old > next)
                || (change == Change::Rollback && old <= next)
            {
                return Err(Refusal::VersionDirection);
            }
        } else if matches!(change, Change::Update | Change::Rollback) {
            return Err(Refusal::Stale);
        }
        let slot = self.0.entry(key).or_default();
        let managed = slot.current.is_some() && slot.sync == slot.current;
        let version = revision.version.clone();
        slot.versions.entry(version.clone()).or_insert(revision);
        if change == Change::Sync || managed {
            slot.sync = Some(version.clone());
        }
        slot.current = Some(version);
        Ok(())
    }

    /// Remove the active pointer, not the snapshot. Sync never removes an
    /// unmanaged selection.
    pub fn unlink(&mut self, key: &Key, expected: &str, prune: bool) -> Result<(), Refusal> {
        let slot = self.0.get_mut(key).ok_or(Refusal::Stale)?;
        if slot.current.as_deref() != Some(expected) {
            return Err(Refusal::Stale);
        }
        if prune && slot.sync != slot.current {
            return Err(Refusal::Unmanaged);
        }
        slot.current = None;
        slot.sync = None;
        Ok(())
    }

    pub fn grants(&self, key: &Key, approvals: &dyn Approvals) -> Option<BTreeSet<String>> {
        let active = self.active(key)?;
        let granted = approvals.grants(key, active)?;
        Some(
            granted
                .intersection(&active.requested_grants)
                .cloned()
                .collect(),
        )
    }
}

fn runtime_id(s: &str) -> bool {
    s.len() <= 40
        && s.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && s.bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

fn package_name(s: &str) -> bool {
    s.len() <= 100
        && s.split('-').all(|part| {
            !part.is_empty()
                && part
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
        })
}

fn digest(s: &str) -> bool {
    s.len() == 64
        && s.bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn component(s: &str) -> Option<u32> {
    (!s.is_empty()
        && s.len() <= 9
        && (s.len() == 1 || !s.starts_with('0'))
        && s.bytes().all(|b| b.is_ascii_digit()))
    .then(|| s.parse().ok())
    .flatten()
}

fn version_key(v: &str) -> Option<(u32, u32, u32, u8, u32)> {
    let (a, rest) = v.split_once('.')?;
    let (b, c) = rest.split_once('.')?;
    let (patch, stage, n) = if let Some(i) = c.find(|ch: char| !ch.is_ascii_digit()) {
        let (patch, s) = c.split_at(i);
        let (order, number) = if let Some(n) = s.strip_prefix('a') {
            (0, n)
        } else if let Some(n) = s.strip_prefix('b') {
            (1, n)
        } else {
            (2, s.strip_prefix("rc")?)
        };
        (patch, order, component(number)?)
    } else {
        (c, 3, 0)
    };
    Some((component(a)?, component(b)?, component(patch)?, stage, n))
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Receipt;
    impl Approvals for Receipt {
        fn grants(&self, _: &Key, r: &Revision) -> Option<BTreeSet<String>> {
            (r.digest == "a".repeat(64)).then(|| BTreeSet::from(["read".into(), "unused".into()]))
        }
    }
    fn revision(version: &str) -> Revision {
        Revision {
            version: version.into(),
            source: Source::Git {
                repository: "fixture".into(),
                folder: "".into(),
                revision: "a".repeat(40),
            },
            digest: "a".repeat(64),
            requested_grants: BTreeSet::from(["read".into(), "write".into()]),
            contributes: Contributions::default(),
        }
    }
    #[test]
    fn approved_snapshots_keep_history_and_roll_back_without_widening_grants() {
        let mut r = Registry::default();
        let key = Key {
            scope: Scope::Global,
            runtime: "future-runtime".into(),
            name: "demo".into(),
        };
        r.select(
            key.clone(),
            revision("1.0.0rc1"),
            Change::Sync,
            None,
            &Receipt,
        )
        .unwrap();
        assert_eq!(
            r.grants(&key, &Receipt).unwrap(),
            BTreeSet::from(["read".into()])
        );
        r.select(
            key.clone(),
            revision("1.0.0"),
            Change::Update,
            Some("1.0.0rc1"),
            &Receipt,
        )
        .unwrap();
        assert!(r.managed(&key));
        let mut changed = revision("1.0.0");
        changed.source = Source::Local("other".into());
        assert_eq!(
            r.select(
                key.clone(),
                changed,
                Change::Update,
                Some("1.0.0"),
                &Receipt
            ),
            Err(Refusal::Immutable)
        );
        let mut unknown = revision("1.1.0");
        unknown.digest = "b".repeat(64);
        assert_eq!(
            r.select(
                key.clone(),
                unknown,
                Change::Update,
                Some("1.0.0"),
                &Receipt
            ),
            Err(Refusal::Approval)
        );
        r.select(
            key.clone(),
            revision("1.0.0rc1"),
            Change::Rollback,
            Some("1.0.0"),
            &Receipt,
        )
        .unwrap();
        r.unlink(&key, "1.0.0rc1", true).unwrap();
        assert!(r.active(&key).is_none());
        assert_eq!(r.versions(&key).count(), 2);
    }
}
