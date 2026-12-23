//! One fresh-person exchange per pinned private connection. The host drops
//! outstanding state on disconnect, never looks it up by a peer-supplied ID,
//! and serializes each call with journal and admission updates.
use super::{
    Applicant, Claim, History, IdentityId, Invalid, Invitation, Kind, LIFETIME, Mode, Parties,
    Registry, Surface, millis,
};
use vis_codec::etag::sha256;
use vis_crypto::genesis::Genesis;

// A self-asserted identity is only a candidate. The owner must independently
// scan and confirm this exact pair before any membership can be recorded.
fn candidate(bytes: &[u8], kind: Kind, registry: &impl Registry) -> Result<History, Invalid> {
    if bytes.len() > 65536 {
        return Err(Invalid);
    }
    let [doc, identity, recovery]: [String; 3] =
        serde_json::from_slice(bytes).map_err(|_| Invalid)?;
    let document = doc.as_bytes();
    let id = IdentityId::from_genesis(document)?;
    let genesis = Genesis::verify(kind, id, document, identity.as_bytes(), recovery.as_bytes())?;
    History::restore(genesis, [], registry)
}

#[derive(Debug)]
pub struct Candidates {
    human: History,
    client: History,
}
impl Candidates {
    pub(crate) fn into_parts(self) -> (History, History) {
        (self.human, self.client)
    }

    pub fn parties<'a>(&'a self, gateway: &'a History) -> Parties<'a> {
        Parties {
            gateway,
            human: &self.human,
            client: &self.client,
        }
    }
}

#[derive(Debug)]
pub struct Challenge {
    claim: Claim,
    pair: Candidates,
}
impl Invitation {
    /// Gateway epoch and absolute deadline on the authenticated channel only.
    pub fn browser_window(&self) -> Result<(u64, u64), Invalid> {
        let offer = self.0.as_ref().ok_or(Invalid)?;
        offer.fresh()?;
        if offer.surface != Surface::Browser || offer.mode != Mode::Person(None) {
            return Err(Invalid);
        }
        Ok((
            offer.epoch,
            millis(offer.issued.checked_add(LIFETIME).ok_or(Invalid)?)?,
        ))
    }
    pub fn browser(
        mut self,
        gateway: &History,
        registry: &impl Registry,
        scan: &str,
        human: &[u8],
        client: &[u8],
        nonce: [u8; 32],
    ) -> Result<Challenge, Invalid> {
        self.browser_window()?;
        if self.link()? != scan {
            return Err(Invalid);
        }
        let pair = Candidates {
            human: candidate(human, Kind::Human, registry)?,
            client: candidate(client, Kind::Client, registry)?,
        };
        let claim = self.begin(
            scan,
            Mode::Person(None),
            &pair.parties(gateway),
            registry,
            nonce,
        )?;
        Ok(Challenge { claim, pair })
    }
}
impl Challenge {
    pub fn document(&self) -> Result<&[u8], Invalid> {
        self.claim.document()
    }
    /// Acknowledge only after retaining the applicant. Never send the QR.
    pub fn submit(
        self,
        gateway: &History,
        registry: &impl Registry,
        human: &[u8],
        client: &[u8],
    ) -> Result<(Candidates, Applicant, [u8; 32]), Invalid> {
        if human.len() > 65536 || client.len() > 65536 {
            return Err(Invalid);
        }
        let applicant = self
            .claim
            .apply(&self.pair.parties(gateway), registry, human, client)?;
        let receipt = sha256(applicant.qr.as_bytes());
        Ok((self.pair, applicant, receipt))
    }
}
