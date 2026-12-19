//! Signed transition log. Never pick a fork by time, arrival order or epoch.
//! Missing parents require resync. Incompatible recovery roots require re-pairing.
#[cfg(feature = "recovery")]
pub mod recovery;
use super::{Genesis, Keys, Object, check};
use crate::IdentityId;
use crate::jws::{Context, Invalid, PublicPair, Purpose, SigningPair};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde::Serialize;
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::Arc,
};

pub type Head = [u8; 32];

/// Canonical transition terms. Parents are strictly sorted raw digests.
/// A replacement recovery pair denotes recovery, not an ordinary rotation.
#[derive(Debug)]
pub struct Change {
    pub parents: Vec<Head>,
    pub epoch: u64,
    pub identity: PublicPair,
    pub recovery: Option<PublicPair>,
}

#[derive(Debug)]
pub struct Record {
    pub change: Change,
    pub approval: Vec<u8>,
    pub possession: Vec<u8>,
    pub recovery_possession: Option<Vec<u8>>,
}

impl Record {
    /// Decode an untrusted ordinary rotation from private storage. This is
    /// not proof of authority. Replay through History before using the keys.
    pub fn decode_rotation(bytes: &[u8]) -> Result<Self, Invalid> {
        let (parent, epoch, Object(keys), approval, possession): (
            Head,
            u64,
            Object<Keys>,
            Vec<u8>,
            Vec<u8>,
        ) = serde_json::from_slice(bytes).map_err(|_| Invalid)?;
        Ok(Self {
            change: Change {
                parents: vec![parent],
                epoch,
                identity: keys.import()?,
                recovery: None,
            },
            approval,
            possession,
            recovery_possession: None,
        })
    }
}

impl Change {
    fn document(&self, id: IdentityId) -> Result<Vec<u8>, Invalid> {
        #[derive(Serialize)]
        struct Body {
            epoch: u64,
            id: String,
            identity: Object<Keys>,
            parents: Vec<String>,
            recovery: Option<Object<Keys>>,
        }
        if self.parents.is_empty()
            || self.parents.len() > 128
            || !self.parents.is_sorted_by(|a, b| a < b)
            || !(1..=9_007_199_254_740_991).contains(&self.epoch)
        {
            return Err(Invalid);
        }
        serde_json::to_vec(&Body {
            epoch: self.epoch,
            id: Url::encode_string(id.as_bytes()),
            identity: Keys::encode(&self.identity),
            parents: self.parents.iter().map(|p| Url::encode_string(p)).collect(),
            recovery: self.recovery.as_ref().map(Keys::encode),
        })
        .map_err(|_| Invalid)
    }
}

/// Durable host port. Keep a rollback-resistant seal per ID outside backup state.
/// Atomically append the record and replace the seal only on an exact match.
/// Missing or uncertain synchronization must fail closed, including on reads.
/// If an append cannot commit, durably fence that identity until trusted resync:
/// another reader must not restore a pre-fork snapshot after a failed write.
pub trait Journal {
    fn current(&self, id: IdentityId, seal: Head) -> bool;
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, record: &Record) -> bool;
}

#[derive(Debug)]
struct Node {
    epoch: u64,
    parents: Vec<Head>,
    identity: Arc<PublicPair>,
    recovery: Arc<PublicPair>,
}

fn overlaps(a: &PublicPair, b: &PublicPair) -> bool {
    a.ml.0 == b.ml.0 || a.ed.0 == b.ed.0
}

#[derive(Debug)]
pub struct History {
    pub(super) kind: super::Kind,
    id: IdentityId,
    nodes: BTreeMap<Head, Node>,
    heads: BTreeSet<Head>,
    seal: Head,
    blocked: bool,
}

impl History {
    /// Provision the initial journal seal with the pinned genesis ID at enrollment only.
    pub fn restore(
        genesis: Genesis,
        log: impl IntoIterator<Item = Record>,
        journal: &impl Journal,
    ) -> Result<Self, Invalid> {
        let id = genesis.id();
        let seal = *id.as_bytes();
        let node = Node {
            epoch: 0,
            parents: vec![],
            identity: Arc::new(genesis.identity),
            recovery: Arc::new(genesis.recovery),
        };
        let mut state = Self {
            kind: genesis.kind,
            id,
            nodes: BTreeMap::from([(seal, node)]),
            heads: BTreeSet::from([seal]),
            seal,
            blocked: false,
        };
        for record in log {
            let (head, node) = state.validate(&record)?;
            if state.nodes.contains_key(&head) {
                return Err(Invalid);
            }
            state.install(head, node);
        }
        journal
            .current(id, state.seal)
            .then_some(state)
            .ok_or(Invalid)
    }

    pub fn kind(&self) -> super::Kind {
        self.kind
    }

    pub fn id(&self) -> IdentityId {
        self.id
    }
    /// All signing and recovery components, including retired keys. For
    /// cross-identity reuse checks only, never evidence of active authority.
    pub fn key_fingerprints(&self) -> BTreeSet<[u8; 32]> {
        self.nodes
            .values()
            .flat_map(|node| [&node.identity, &node.recovery])
            .flat_map(|keys| {
                [
                    *keys.ml.fingerprint().as_bytes(),
                    *keys.ed.fingerprint().as_bytes(),
                ]
            })
            .collect()
    }

    /// Only persist a verified ordinary rotation at the sole installed head.
    /// Recovery and forks require a separate host reconciliation path.
    pub fn encode_rotation(&self, record: &Record) -> Result<Vec<u8>, Invalid> {
        let change = &record.change;
        let [parent] = change.parents.as_slice() else {
            return Err(Invalid);
        };
        if self.blocked || change.recovery.is_some() || self.heads() != [self.validate(record)?.0] {
            return Err(Invalid);
        }
        serde_json::to_vec(&(
            parent,
            change.epoch,
            Keys::encode(&change.identity),
            &record.approval,
            &record.possession,
        ))
        .map_err(|_| Invalid)
    }

    pub fn heads(&self) -> Vec<Head> {
        self.heads.iter().copied().collect()
    }

    /// A snapshot only. Serialize dispatch with journal changes at the host.
    pub fn active(&self, journal: &impl Journal) -> Option<(u64, &PublicPair)> {
        if self.blocked || self.heads.len() != 1 || !journal.current(self.id, self.seal) {
            return None;
        }
        let node = self.nodes.get(self.heads.first()?)?;
        Some((node.epoch, &node.identity))
    }

    fn check_unused_keys(&self, change: &Change, past: &BTreeSet<Head>) -> Result<(), Invalid> {
        for head in past.iter().chain(&change.parents) {
            let node = self.nodes.get(head).ok_or(Invalid)?;
            if std::iter::once(&change.identity)
                .chain(&change.recovery)
                .any(|new| overlaps(new, &node.identity) || overlaps(new, &node.recovery))
            {
                return Err(Invalid);
            }
        }
        Ok(())
    }

    fn prior(&self, change: &Change) -> Result<(&PublicPair, Context), Invalid> {
        let recovery = change.recovery.is_some();
        if !recovery && change.parents.len() != 1 {
            return Err(Invalid);
        }
        let first = self
            .nodes
            .get(change.parents.first().ok_or(Invalid)?)
            .ok_or(Invalid)?;
        let mut epoch = first.epoch;
        let mut past = BTreeSet::new();
        let mut stack = vec![];
        for head in &change.parents {
            let parent = self.nodes.get(head).ok_or(Invalid)?;
            if parent.recovery.ml.0 != first.recovery.ml.0
                || parent.recovery.ed.0 != first.recovery.ed.0
            {
                return Err(Invalid);
            }
            epoch = epoch.max(parent.epoch);
            stack.extend(parent.parents.iter().copied());
        }
        if epoch.checked_add(1) != Some(change.epoch) {
            return Err(Invalid);
        }
        while let Some(head) = stack.pop() {
            if past.insert(head) {
                stack.extend(
                    self.nodes
                        .get(&head)
                        .ok_or(Invalid)?
                        .parents
                        .iter()
                        .copied(),
                );
            }
        }
        if change.parents.iter().any(|h| past.contains(h)) {
            return Err(Invalid);
        }
        self.check_unused_keys(change, &past)?;
        check(
            &change.identity,
            change.recovery.as_ref().unwrap_or(&first.recovery),
        )?;
        let (key, purpose) = if recovery {
            (&first.recovery, Purpose::Recovery)
        } else {
            (&first.identity, Purpose::Rotation)
        };
        Ok((
            key,
            Context {
                signer: self.id,
                epoch,
                purpose,
            },
        ))
    }

    /// Sign a successor of the current head, or a recovery covering every known head.
    pub fn sign(
        &self,
        journal: &impl Journal,
        prior: &SigningPair,
        new: &SigningPair,
        kit: Option<&SigningPair>,
    ) -> Result<Record, Invalid> {
        if self.blocked || !journal.current(self.id, self.seal) {
            return Err(Invalid);
        }
        let epoch = self
            .nodes
            .values()
            .map(|n| n.epoch)
            .max()
            .ok_or(Invalid)?
            .checked_add(1)
            .ok_or(Invalid)?;
        let change = Change {
            parents: self.heads(),
            epoch,
            identity: new.public_keys()?,
            recovery: kit.map(SigningPair::public_keys).transpose()?,
        };
        let doc = change.document(self.id)?;
        let (key, ctx) = self.prior(&change)?;
        let approval = prior.sign(ctx, &doc)?;
        key.verify(ctx, &doc, &approval)?;
        let context = Context {
            signer: self.id,
            epoch,
            purpose: Purpose::NewIdentityKey,
        };
        Ok(Record {
            approval,
            change,
            possession: new.sign(context, &doc)?,
            recovery_possession: kit
                .map(|k| {
                    k.sign(
                        Context {
                            purpose: Purpose::NewRecoveryKey,
                            ..context
                        },
                        &doc,
                    )
                })
                .transpose()?,
        })
    }

    fn validate(&self, record: &Record) -> Result<(Head, Node), Invalid> {
        let change = &record.change;
        let doc = change.document(self.id)?;
        let (key, ctx) = self.prior(change)?;
        key.verify(ctx, &doc, &record.approval)?;
        let context = Context {
            signer: self.id,
            epoch: change.epoch,
            purpose: Purpose::NewIdentityKey,
        };
        change.identity.verify(context, &doc, &record.possession)?;
        let recovery = match (&change.recovery, &record.recovery_possession) {
            (Some(pair), Some(proof)) => {
                pair.verify(
                    Context {
                        purpose: Purpose::NewRecoveryKey,
                        ..context
                    },
                    &doc,
                    proof,
                )?;
                Arc::new(Keys::encode(pair).0.import()?)
            }
            (None, None) => self
                .nodes
                .get(change.parents.first().ok_or(Invalid)?)
                .ok_or(Invalid)?
                .recovery
                .clone(),
            _ => return Err(Invalid),
        };
        let head = Sha256::new()
            .chain_update(b"vis:identity:transition\0")
            .chain_update(doc)
            .finalize()
            .into();
        Ok((
            head,
            Node {
                epoch: change.epoch,
                parents: change.parents.clone(),
                identity: Arc::new(Keys::encode(&change.identity).0.import()?),
                recovery,
            },
        ))
    }

    fn next_seal(&self, head: Head) -> Head {
        Sha256::new()
            .chain_update(b"vis:identity:journal\0")
            .chain_update(self.seal)
            .chain_update(head)
            .finalize()
            .into()
    }
    fn install(&mut self, head: Head, node: Node) {
        self.seal = self.next_seal(head);
        for parent in &node.parents {
            self.heads.remove(parent);
        }
        self.heads.insert(head);
        self.nodes.insert(head, node);
    }

    /// A valid late sibling freezes authority even if a newer epoch was seen.
    /// Failed persistence requires trusted resync; never keep using the old key.
    pub fn apply(&mut self, journal: &mut impl Journal, record: &Record) -> Result<(), Invalid> {
        if self.blocked || !journal.current(self.id, self.seal) {
            return Err(Invalid);
        }
        let (head, node) = self.validate(record)?;
        if self.nodes.contains_key(&head) {
            return Ok(());
        }
        self.blocked = true;
        if !journal.append(self.id, self.seal, self.next_seal(head), record) {
            return Err(Invalid);
        }
        self.install(head, node);
        self.blocked = false;
        Ok(())
    }
}
