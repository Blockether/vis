//! Browser enrollment only. The host serializes both anchored stores, the live
//! membership policy and journal. Never provision in response to a login.
use super::{ApprovalKind, Decision, Invalid, Ledger, Outcome, Parties, Policy, Review};
use crate::client_proof::{credentials, enrollment::Registration, roster::browser};
use vis_store_sqlite::{admission::Pins, credentials::Credentials};

fn admitted(
    decision: &Decision,
    pins: &Pins,
    p: &Parties<'_>,
    live: &impl Policy,
) -> Result<Registration, Invalid> {
    let target = browser(p);
    let record = crate::client_proof::enrollment::check(target, p, live)?;
    if !matches!(decision.outcome, Outcome::Guest | Outcome::Member)
        || decision.scope.gateway != *target.gateway.as_bytes()
        || decision.human != *target.human.as_bytes()
        || decision.client != *target.client.as_bytes()
        || *pins != super::pins(&record)
    {
        return Err(Invalid);
    }
    Ok(record)
}

impl Review {
    /// A one-time projection of this review, never a repair of an old decision.
    pub(in crate::client_proof) fn provision_browser(
        &self,
        ledger: &Ledger,
        db: &mut Credentials,
        p: &Parties<'_>,
        live: &impl Policy,
    ) -> Result<(Decision, Registration, ApprovalKind), Invalid> {
        let kind = self
            .unprojected
            .lock()
            .map_err(|_| Invalid)?
            .take()
            .ok_or(Invalid)?;
        self.check(p, live)?;
        let (decision, pins) = ledger
            .registration(self.offer.invitation)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        let record = admitted(&decision, &pins, p, live)?;
        if decision != self.decision(decision.outcome) || self.prompt().target != record.target {
            return Err(Invalid);
        }
        if kind == ApprovalKind::Repeat {
            credentials::readmit(db, &record, &decision, || {
                self.applicant.offer.fresh().is_ok()
            })?;
        } else {
            credentials::provision(db, &record)?;
        }
        Ok((decision, record, kind))
    }
}

/// Rebuild an approved browser. The caller selected the admission by its
/// anchored credential binding, never by invitation sort order.
pub(in crate::client_proof) fn restore_browser(
    decision: &Decision,
    pins: &Pins,
    db: &Credentials,
    p: &Parties<'_>,
    live: &impl Policy,
) -> Result<Registration, Invalid> {
    let record = admitted(decision, pins, p, live)?;
    let client = credentials::client(record.target)?;
    let saved = credentials::restore_approval(db, record.target, p, live)?;
    if db.client_head(client).map_err(|_| Invalid)? != saved.client_head {
        return Err(Invalid);
    }
    db.generation(client, None).map_err(|_| Invalid)?;
    Ok(saved)
}
