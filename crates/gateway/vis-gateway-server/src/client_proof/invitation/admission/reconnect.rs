//! Browser enrollment only. The host serializes both anchored stores, the live
//! membership policy and journal. Never provision in response to a login.
use super::{
    ClientPurpose, Decision, Invalid, Ledger, Outcome, PairingRegistry, Parties, Review, Surface,
    Target,
};
use crate::client_proof::{credentials, enrollment::Registration};
use vis_store_sqlite::credentials::Credentials;

fn admitted(
    ledger: &Ledger,
    p: &Parties<'_>,
    live: &impl PairingRegistry,
) -> Result<(Decision, Registration), Invalid> {
    let target = Target {
        gateway: p.gateway.id(),
        human: p.human.id(),
        client: p.client.id(),
        surface: Surface::Browser,
        client_purpose: ClientPurpose::Interactive,
    };
    live.require_member(target.human)?;
    let (decision, pins) = ledger
        .registration(*target.client.as_bytes())
        .map_err(|_| Invalid)?
        .ok_or(Invalid)?;
    let record = target.check(p, live)?;
    if !matches!(decision.outcome, Outcome::Guest | Outcome::Member)
        || decision.scope.gateway != *target.gateway.as_bytes()
        || decision.human != *target.human.as_bytes()
        || decision.client != *target.client.as_bytes()
        || pins != super::pins(&record)
    {
        return Err(Invalid);
    }
    Ok((decision, record))
}

impl Review {
    /// One-time projection immediately after this approval. A crash between
    /// commits leaves login closed. No implicit repair or re-enrollment.
    pub fn provision_browser(
        &self,
        ledger: &Ledger,
        db: &mut Credentials,
        p: &Parties<'_>,
        live: &impl PairingRegistry,
    ) -> Result<(), Invalid> {
        let (decision, record) = admitted(ledger, p, live)?;
        if decision != self.decision(decision.outcome) || self.prompt().target != record.target {
            return Err(Invalid);
        }
        self.applicant.offer.fresh()?;
        credentials::provision(db, &record)
    }
}

/// Rebuild the host index before accepting challenges. Only original, active
/// histories are supported here. The existing Authority checks each exchange;
/// operation rights and ongoing membership checks remain separate.
pub fn restore_browser(
    ledger: &Ledger,
    db: &Credentials,
    p: &Parties<'_>,
    live: &mut impl PairingRegistry,
) -> Result<Target, Invalid> {
    let (_, record) = admitted(ledger, p, live)?;
    let client = credentials::client(record.target)?;
    let saved = credentials::restore_approval(db, record.target, p, live)?;
    if db.client_head(client).map_err(|_| Invalid)? != saved.client_head {
        return Err(Invalid);
    }
    db.generation(client, None).map_err(|_| Invalid)?;
    live.insert_member_client(&saved)?;
    Ok(saved.target)
}
