//! A scoped host decision, independent of the person invitation.
use super::*;
use crate::client_proof::{
    authority::{
        Client,
        picker::{self, Directory, Folders},
    },
    credentials::Credential,
};
use vis_gateway_core::membership::Role;

pub(super) struct Roles {
    owner: Target,
    home: Directory,
}

impl picker::Membership for Roles {
    fn installation(&self) -> &[Directory] {
        std::slice::from_ref(&self.home)
    }
    fn current<T>(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        if gateway != self.owner.gateway || human != self.owner.human {
            return Err(Invalid);
        }
        use_role(Role::Owner, 1)
    }
}

pub(super) type Operator = picker::Operator<Host, Roles>;

pub(super) fn operator(
    db: Credentials,
    live: Host,
    owner: Target,
    workspace: &Path,
    approved: bool,
) -> Operator {
    let home = Directory::pin(&env::current_dir().unwrap()).unwrap();
    let mut operator = Operator::new(db, live, Roles { owner, home });
    operator.protect(&[workspace.join("Private")]).unwrap();
    if approved {
        operator
            .approve(owner, picker::Scope::Scoped(workspace.to_owned()))
            .unwrap();
    }
    operator
}

pub(super) fn exercise(
    browser: &mut projects::Browser,
    owner: &personal::Owner,
    alice: &Credential,
    post: &std::sync::mpsc::Receiver<crate::server::test_login::Post>,
    tickets: &[String],
) {
    let parties = owner.parties(&browser.gateway);
    let op = &mut browser.operator;
    macro_rules! client {
        () => {
            Client {
                authority: op.authority(),
                credential: alice,
                target: owner.target,
                parties: &parties,
            }
        };
    }
    let bob = Parties {
        gateway: &browser.gateway,
        human: &browser.human,
        client: &browser.client,
    };
    let other = || Client {
        authority: op.authority(),
        credential: &browser.current,
        target: browser.target,
        parties: &bob,
    };
    assert!(Folders::new(&op.picker(), other(), &["Reports"]).is_err());
    assert!(Folders::new(&op.picker(), client!(), &["Private"]).is_err());
    let folders = Folders::new(&op.picker(), client!(), &["Reports"]).unwrap();
    for (index, expected) in [
        json!({"hostFolders":true}),
        json!({"chooseFolder":"Reports"}),
    ]
    .iter()
    .enumerate()
    {
        let request = post.recv_timeout(WAIT).unwrap();
        assert_eq!(
            &serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
            expected
        );
        assert!(
            folders
                .dispatch(&op.picker(), other(), &request.proof, |_| panic!("member"))
                .is_err()
        );
        folders
            .dispatch(&op.picker(), client!(), &request.proof, |value| {
                assert_eq!(
                    value,
                    if index == 0 {
                        json!({"folders":["Reports"]})
                    } else {
                        json!(true)
                    }
                );
                request
                    .accepted
                    .send(
                        serde_json::to_vec(&json!({"value":value,"next":tickets[index]})).unwrap(),
                    )
                    .unwrap();
            })
            .unwrap();
    }
    op.withdraw(owner.target).unwrap();
    let request = post.recv_timeout(WAIT).unwrap();
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
        json!({"hostFolders":true})
    );
    assert!(
        folders
            .dispatch(&op.picker(), client!(), &request.proof, |_| panic!(
                "withdrawn"
            ))
            .is_err()
    );
    request
        .accepted
        .send(serde_json::to_vec(&json!({"value":{"denied":true},"next":tickets[2]})).unwrap())
        .unwrap();
}
