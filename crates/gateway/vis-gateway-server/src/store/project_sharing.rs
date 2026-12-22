//! A host-approved offer for one manager, project and recipient. Never take
//! rights, deadlines or a replacement recipient from a browser decision.
use super::{Pin, Requests, Right};
use crate::client_proof::{
    authority::Client,
    credentials::{Approved, Login},
    enrollment::Target,
};
use vis_crypto::genesis::HumanId;
use vis_store::{Error, Result};

#[derive(Clone)]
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

/// The host chooses the manager login and offer. A request can only confirm
/// one transition. Acceptance and every later edit recheck live authority.
pub(crate) struct Manager {
    target: Target,
    login: Login,
    state: State,
}

enum State {
    Pending(Offer),
    Accepted(Sharing),
}

// Externally tagged newtype variants require exactly one key. Decode the
// original bytes so duplicate keys cannot collapse into a single decision.
#[derive(serde::Deserialize)]
#[serde(rename_all = "lowercase")]
enum Command {
    Manage(bool),
    Share(bool),
    Withdraw(bool),
}

impl Command {
    fn parse(body: &[u8]) -> Result<Self> {
        match serde_json::from_slice(body) {
            Ok(command @ (Self::Manage(true) | Self::Share(true) | Self::Withdraw(true))) => {
                Ok(command)
            }
            _ => Err(Error::Closed),
        }
    }
}

impl Manager {
    pub(crate) fn new(offer: Offer, client: &Client<'_, impl Approved>) -> Self {
        Self {
            target: client.target,
            login: client.credential.login(),
            state: State::Pending(offer),
        }
    }

    pub(crate) fn apply(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
    ) -> Result<Option<Pin>> {
        if self.target != client.target || !self.login.matches(client.credential) {
            return Err(Error::Closed);
        }
        match (&mut self.state, Command::parse(body)?) {
            (State::Pending(offer), Command::Manage(true)) => {
                let accepted = offer
                    .clone()
                    .accept(requests, client)
                    .map_err(|_| Error::Closed)?;
                self.state = State::Accepted(accepted);
                Ok(None)
            }
            (
                State::Accepted(sharing),
                command @ (Command::Share(true) | Command::Withdraw(true)),
            ) => sharing
                .set_read_only(requests, client, matches!(command, Command::Share(true)))
                .map(Some)
                .map_err(|_| Error::Closed),
            _ => Err(Error::Closed),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        client_proof::tests::enrollment::credentials::council::{with_clients, with_people},
        store::{
            backend::Backend,
            project_admin::{Action, ProjectAdmin},
        },
    };
    use std::{fs, os::unix::fs::DirBuilderExt};

    const MANAGE: &[u8] = br#"{"manage":true}"#;
    const SHARE: &[u8] = br#"{"share":true}"#;
    const WITHDRAW: &[u8] = br#"{"withdraw":true}"#;

    #[test]
    fn management_accepts_only_one_affirmative_action() {
        for body in [MANAGE, SHARE, WITHDRAW] {
            assert!(Command::parse(body).is_ok());
        }
        let invalid: &[&[u8]] = &[
            b"{}",
            b"null",
            b"[true]",
            br#""manage""#,
            br#"["share",true]"#,
            br#"{"manage":false}"#,
            br#"{"share":0}"#,
            br#"{"withdraw":"true"}"#,
            br#"{"share":[true]}"#,
            br#"{"manage":true,"manage":true}"#,
            br#"{"share":true,"withdraw":true}"#,
            br#"{"share":true,"project":"other"}"#,
            br#"{"withdraw":true,"recipient":null}"#,
            br#"{"share":true}{}"#,
        ];
        for body in invalid {
            assert!(
                matches!(Command::parse(body), Err(Error::Closed)),
                "{body:?}"
            );
        }
    }

    #[tokio::test]
    async fn manager_binds_a_single_login_and_preserves_state_after_denial() {
        let (_, home) = crate::host::runtime::scratch::create("vis-project-sharing-").unwrap();
        let home = home.canonicalize().unwrap();
        fs::DirBuilder::new()
            .mode(0o700)
            .create(home.join("council"))
            .unwrap();
        let mut setup = None;
        with_people(|clients, people| setup = Some((clients.client(0).target.gateway, people)));
        let (gateway, [manager, recipient]) = setup.unwrap();
        let (store, mut admin, worker) =
            ProjectAdmin::fixture(Backend::SqliteMemory, home.clone(), gateway)
                .await
                .unwrap();
        let project = "11111111-2222-4333-8444-555555555555";
        let until = u64::MAX;
        let appoint = || vec![(Right::Read, until), (Right::Share, until)];
        let old = admin
            .appoint(manager, project, until, appoint())
            .await
            .unwrap();
        let mandate = admin
            .appoint(manager, project, until, appoint())
            .await
            .unwrap();
        store
            .call(move |mut requests| {
                with_clients(|mut clients| {
                    let offer = |mandate| Offer {
                        project: project.into(),
                        recipient,
                        mandate,
                        until,
                    };
                    let denied = |result| assert!(matches!(result, Err(Error::Closed)));
                    let mut stale = Manager::new(offer(old), &clients.client(0));
                    denied(stale.apply(&mut requests, clients.client(0), MANAGE));
                    let mut access = Manager::new(offer(mandate), &clients.client(0));
                    denied(access.apply(&mut requests, clients.client(1), MANAGE));
                    denied(access.apply(&mut requests, clients.client(0), SHARE));
                    denied(access.apply(
                        &mut requests,
                        clients.client(0),
                        br#"{"manage":true,"manage":true}"#,
                    ));
                    assert!(
                        access
                            .apply(&mut requests, clients.client(0), MANAGE)
                            .unwrap()
                            .is_none()
                    );
                    denied(access.apply(&mut requests, clients.client(0), MANAGE));
                    denied(access.apply(&mut requests, clients.client(1), SHARE));
                    let pin = access
                        .apply(&mut requests, clients.client(0), SHARE)
                        .unwrap()
                        .unwrap();
                    denied(access.apply(&mut requests, clients.client(0), SHARE));
                    denied(access.apply(&mut requests, clients.client(1), WITHDRAW));
                    denied(access.apply(
                        &mut requests,
                        clients.client(0),
                        br#"{"withdraw":true,"until":0}"#,
                    ));
                    requests
                        .perform(&clients.client(1), project, &pin, Action::Read, || Ok(()))
                        .unwrap();
                    assert!(
                        requests
                            .perform(&clients.client(1), project, &pin, Action::Write, || panic!(
                                "write"
                            ))
                            .is_err()
                    );
                    assert!(
                        access
                            .apply(&mut requests, clients.client(0), WITHDRAW)
                            .unwrap()
                            .is_some()
                    );
                    assert!(
                        requests
                            .perform(&clients.client(1), project, &pin, Action::Read, || panic!(
                                "revoked"
                            ))
                            .is_err()
                    );
                    clients.login_again(0, 5);
                    denied(access.apply(&mut requests, clients.client(0), SHARE));
                });
                Ok(())
            })
            .await
            .unwrap();
        drop((store, admin));
        worker.join().unwrap();
        fs::remove_dir_all(home).unwrap();
    }
}
