//! A host-approved offer for one manager, project and recipient. Never take
//! rights, deadlines or a replacement recipient from a browser decision.
use super::{Pin, Requests, Right};
use crate::client_proof::{
    authority::Client,
    credentials::{Approved, Login},
};
use vis_crypto::genesis::HumanId;
use vis_store::{Error, Result};

pub(crate) struct Offer {
    pub project: String,
    pub recipient: HumanId,
    pub mandate: Pin,
    pub until: u64,
}

pub(crate) struct Sharing {
    offer: Offer,
    login: Login,
    revision: u64,
    active: bool,
}

impl Offer {
    pub(crate) fn accept(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
    ) -> Result<Sharing> {
        let login = client.credential.login();
        let (mandate, revision) = requests.0.project_archive()?.accept_for_recipient(
            client,
            &self.project,
            &self.mandate,
            self.recipient,
        )?;
        Ok(Sharing {
            offer: Offer { mandate, ..self },
            login,
            revision,
            active: false,
        })
    }
}

impl Sharing {
    pub(crate) fn set_read_only(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        enabled: bool,
    ) -> Result<Pin> {
        if self.active == enabled || !self.login.matches(client.credential) {
            return Err(Error::Closed);
        }
        let rights = [(Right::Read, self.offer.until)];
        let next = self.revision.checked_add(1).ok_or(Error::Closed)?;
        let pin = requests.manage(
            client,
            self.offer.recipient,
            &self.offer.project,
            &self.offer.mandate,
            self.revision,
            if enabled { &rights } else { &[] },
        )?;
        self.active = enabled;
        self.revision = next;
        Ok(pin)
    }
}
