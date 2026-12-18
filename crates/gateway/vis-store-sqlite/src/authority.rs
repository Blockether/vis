//! Epoch-zero admission snapshot, not an execution token. Use a private, persistent
//! database per gateway. The host must serialize dispatch with authority and key changes.
use ring::rand::{SecureRandom, SystemRandom};
use rusqlite::{Connection, Transaction, TransactionBehavior};
use sha2::{Digest, Sha256};
use std::{
    path::Path,
    time::{Duration, Instant},
};
use vis_crypto::IdentityId;
use vis_crypto::delegation::{Chain, Checked, Right, Status};
use vis_crypto::jws::SigningPair;

const WINDOW_MS: u64 = 5000;

#[derive(Debug)]
pub struct Authority<'a>(Connection, &'a dyn Checkpoint);

/// Trusted host state outside the SQLite rollback domain. Provision the durable,
/// linearizable register per gateway with `empty_checkpoint()` only at trusted
/// first enrollment. Missing, uncertain or unsynchronized state MUST fail,
/// even on a no-op.
pub trait Checkpoint: std::fmt::Debug {
    /// Atomically replace the current digest with a fresh random fence, returning
    /// (previous, fence). On failure block all access until trusted resync.
    /// Never initialize a missing register here, even for an empty database.
    fn reserve(&self) -> Option<([u8; 32], [u8; 32])>;

    fn compare_exchange(&self, expected: [u8; 32], next: [u8; 32]) -> bool;

    /// Read synchronized identity state for all parties in one linearizable
    /// snapshot. IDs may repeat. Return false for any unknown, frozen or rotated
    /// identity, or if freshness is uncertain. Genesis proof is not live state.
    fn all_live_at_epoch_zero(&self, parties: &[IdentityId]) -> bool;
}

fn digest(time: u64) -> Sha256 {
    Sha256::new()
        .chain_update(b"vis:authority\0")
        .chain_update(time.to_be_bytes())
}

pub fn empty_checkpoint() -> [u8; 32] {
    digest(0).finalize().into()
}

// Commit to all denial IDs (fixed width, sorted), not just a row count. Proofs
// are retained as evidence but never used to clear a denial.
fn checkpoint(db: &Connection) -> rusqlite::Result<[u8; 32]> {
    let time = db.query_row(
        "SELECT observed_at FROM watermark WHERE singleton=1",
        [],
        |r| r.get(0),
    )?;
    let mut hash = digest(time);
    let mut stmt = db.prepare("SELECT grant_id FROM revoked ORDER BY grant_id")?;
    for id in stmt.query_map([], |r| r.get::<_, [u8; 32]>(0))? {
        hash.update([0]);
        hash.update(id?);
    }
    for (tag, sql) in [
        (1u8, "SELECT token FROM pending"),
        (2, "SELECT grant_id FROM revoking ORDER BY grant_id"),
    ] {
        let mut stmt = db.prepare(sql)?;
        for id in stmt.query_map([], |r| r.get::<_, [u8; 32]>(0))? {
            hash.update([tag]);
            hash.update(id?);
        }
    }
    Ok(hash.finalize().into())
}

// Advance the external register first. A crash or failed COMMIT in between
// leaves a mismatch requiring trusted resync, never an old usable snapshot.
fn commit(tx: Transaction<'_>, anchor: &dyn Checkpoint, prior: [u8; 32]) -> rusqlite::Result<bool> {
    if !anchor.compare_exchange(prior, checkpoint(&tx)?) {
        return Ok(false);
    }
    tx.commit()?;
    Ok(true)
}

fn has_pending_denial(db: &Connection) -> rusqlite::Result<bool> {
    db.query_row("SELECT EXISTS(SELECT 1 FROM revoking)", [], |row| {
        row.get(0)
    })
}

#[derive(Debug)]
pub enum Reply {
    Live { observed_at: u64, proof: Vec<u8> },
    Revoked(Vec<u8>),
}

impl<'a> Authority<'a> {
    pub fn open(path: &Path, anchor: &'a dyn Checkpoint) -> rusqlite::Result<Self> {
        if !path.is_absolute() {
            return Err(rusqlite::Error::InvalidPath(path.into()));
        }
        let db = Connection::open(path)?;
        db.execute_batch("PRAGMA journal_mode=DELETE;
            PRAGMA synchronous=FULL;
            CREATE TABLE IF NOT EXISTS pending(singleton INTEGER PRIMARY KEY CHECK(singleton=1),token BLOB NOT NULL);
            CREATE TABLE IF NOT EXISTS revoking(grant_id BLOB PRIMARY KEY);
            CREATE TABLE IF NOT EXISTS revoked(grant_id BLOB PRIMARY KEY, proof BLOB NOT NULL);
            CREATE TABLE IF NOT EXISTS watermark(singleton INTEGER PRIMARY KEY CHECK(singleton=1), observed_at INTEGER NOT NULL);
            INSERT OR IGNORE INTO watermark VALUES(1,0);")?;
        Ok(Self(db, anchor))
    }

    // Anchor an in-flight operation before sampling time or requesting status.
    // Never hold the SQL lock across callbacks. A crash, failed write or failed
    // checkpoint leaves a fence until trusted resync. Revocation can still race.
    fn guarded<T>(
        &mut self,
        chain: &Chain<'_>,
        run: impl FnOnce(&mut Self) -> rusqlite::Result<Option<T>>,
    ) -> Option<T> {
        let parties: Vec<_> = chain.links().iter().flat_map(Checked::parties).collect();
        if !self.1.all_live_at_epoch_zero(&parties) {
            return None;
        }
        let mut token = [0; 32];
        SystemRandom::new().fill(&mut token).ok()?;
        self.fence(&token).ok()?;
        let result = run(self).ok()?;
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)
            .ok()?;
        let prior = checkpoint(&tx).ok()?;
        if tx
            .execute("DELETE FROM pending WHERE token=?1", [token.as_slice()])
            .ok()?
            != 1
        {
            return None;
        }
        let mut allowed = !has_pending_denial(&tx).ok()?;
        for link in chain.links() {
            allowed &= !Self::denied(&tx, link).ok()?;
        }
        // Clear the fence even when a key change invalidates the result.
        if !commit(tx, self.1, prior).ok()? || !allowed {
            return None;
        }
        let result = result?;
        self.1.all_live_at_epoch_zero(&parties).then_some(result)
    }

    fn fence(&mut self, token: &[u8; 32]) -> rusqlite::Result<()> {
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prior = checkpoint(&tx)?;
        if has_pending_denial(&tx)? {
            return Err(rusqlite::Error::InvalidQuery);
        }
        tx.execute("INSERT INTO pending VALUES(1,?1)", [token.as_slice()])?;
        if !commit(tx, self.1, prior)? {
            return Err(rusqlite::Error::InvalidQuery);
        }
        Ok(())
    }

    // Reserve the independent checkpoint before authenticating the denial.
    // Even the first SQLite write can fail. In that case the random reservation
    // matches no usable database snapshot and only trusted resync can unblock it.
    fn begin_denial(&mut self, link: &Checked<'_>, proof: &[u8]) -> rusqlite::Result<bool> {
        let Some((prior, reservation)) = self.1.reserve() else {
            return Ok(false);
        };
        if link.verify_status(Status::Revoked, proof).is_err() {
            self.1.compare_exchange(reservation, prior);
            return Ok(false);
        }
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if checkpoint(&tx)? != prior {
            return Ok(false);
        }
        tx.execute(
            "INSERT OR IGNORE INTO revoking VALUES(?1)",
            [link.id().as_slice()],
        )?;
        if !has_pending_denial(&tx)? {
            return Ok(false);
        }
        commit(tx, self.1, reservation)
    }

    /// Only true acknowledges the denial. A duplicate is idempotent.
    pub fn revoke(&mut self, link: &Checked<'_>, proof: &[u8]) -> bool {
        if !self.begin_denial(link, proof).unwrap_or(false) {
            return false;
        }
        let Ok(tx) = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)
        else {
            return false;
        };
        let Ok(prior) = checkpoint(&tx) else {
            return false;
        };
        if tx
            .execute(
                "INSERT INTO revoked VALUES(?1,?2) ON CONFLICT(grant_id) DO NOTHING",
                (link.id().as_slice(), proof),
            )
            .is_err()
        {
            return false;
        }
        Self::denied(&tx, link).unwrap_or(false)
            && tx.execute(
                "DELETE FROM revoking WHERE grant_id=?1",
                [link.id().as_slice()],
            ) == Ok(1)
            && commit(tx, self.1, prior).unwrap_or(false)
    }

    fn denied(db: &Connection, link: &Checked<'_>) -> rusqlite::Result<bool> {
        db.query_row(
            "SELECT EXISTS(SELECT 1 FROM revoked WHERE grant_id=?1)",
            [link.id().as_slice()],
            |r| r.get::<_, bool>(0),
        )
    }

    // Persist even a clock observation that denies a now-expired grant.
    fn observe(&mut self, chain: &Chain<'_>, now: u64) -> rusqlite::Result<bool> {
        let tx = self
            .0
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prior = checkpoint(&tx)?;
        if tx.execute(
            "UPDATE watermark SET observed_at=?1 WHERE singleton=1 AND observed_at<=?1",
            [now],
        )? != 1
        {
            return Ok(false);
        }
        let mut allowed = true;
        for link in chain.links() {
            if Self::denied(&tx, link)? {
                allowed = false;
                break;
            }
        }
        if !commit(tx, self.1, prior)? {
            return Err(rusqlite::Error::InvalidQuery);
        }
        Ok(allowed)
    }

    /// Sign only for a complete, locally verified path. The host supplies
    /// synchronized key custody and time and serializes issuance with authority changes.
    pub fn answer(
        &mut self,
        chain: &Chain<'_>,
        keys: &SigningPair,
        id: &[u8; 32],
        challenge: [u8; 32],
        clock: impl FnOnce() -> Option<u64>,
    ) -> Option<Reply> {
        let link = chain.links().iter().find(|l| l.id() == id)?;
        self.guarded(chain, |db| {
            let Some(now) = clock() else {
                return Ok(None);
            };
            if !db.observe(chain, now)? || !chain.valid_at(now) {
                return Ok(None);
            }
            let sign = || {
                let (context, body) = link.live_document(challenge, now).ok()?;
                let proof = keys.sign(context, &body).ok()?;
                link.verify_status(
                    Status::Live {
                        challenge,
                        observed_at: now,
                    },
                    &proof,
                )
                .ok()?;
                Some(Reply::Live {
                    observed_at: now,
                    proof,
                })
            };
            Ok(sign())
        })
    }

    /// No positive cache, including on open or after a backup restore. `refresh`
    /// must contact the trusted, synchronized enforcing gateway for each ancestor, never a
    /// restored local signer. Return None on uncertain time or unavailable state.
    pub fn admits_remote(
        &mut self,
        chain: &Chain<'_>,
        request: Right<'_>,
        local: &[Right<'_>],
        mut clock: impl FnMut() -> Option<u64>,
        mut refresh: impl FnMut(&Checked<'_>, [u8; 32]) -> Option<Reply>,
    ) -> bool {
        self.guarded(chain, |db| {
            let Some(start) = clock() else {
                return Ok(None);
            };
            if !db.observe(chain, start)? || !chain.covers(start, request, local) {
                return Ok(None);
            }
            let timer = Instant::now();
            let mut latest = start;
            for link in chain.links() {
                let mut challenge = [0; 32];
                if SystemRandom::new().fill(&mut challenge).is_err() {
                    return Ok(None);
                }
                match refresh(link, challenge) {
                    Some(Reply::Revoked(proof)) => {
                        if link.verify_status(Status::Revoked, &proof).is_ok()
                            && !db.revoke(link, &proof)
                        {
                            return Err(rusqlite::Error::InvalidQuery);
                        }
                        return Ok(None);
                    }
                    Some(Reply::Live { observed_at, proof }) => {
                        if observed_at < start
                            || link
                                .verify_status(
                                    Status::Live {
                                        challenge,
                                        observed_at,
                                    },
                                    &proof,
                                )
                                .is_err()
                        {
                            return Ok(None);
                        }
                        if !db.observe(chain, observed_at)? {
                            return Ok(None);
                        }
                        latest = latest.max(observed_at);
                    }
                    None => return Ok(None),
                }
            }
            let Some(end) = clock() else {
                return Ok(None);
            };
            Ok((db.observe(chain, end)?
                && end >= latest
                && end.saturating_sub(start) <= WINDOW_MS
                && timer.elapsed() <= Duration::from_millis(WINDOW_MS)
                && chain.covers(end, request, local))
            .then_some(()))
        })
        .is_some()
    }
}
