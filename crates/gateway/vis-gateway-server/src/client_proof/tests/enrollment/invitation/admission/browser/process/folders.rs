//! A scoped host decision, independent of the person invitation.
use super::*;
use crate::client_proof::{
    authority::{
        Client,
        picker::{self, Directory, Folders},
    },
    credentials::Credential,
};
use crate::store::project_admin::{Action, ProjectAdmin, ProjectStore};
use vis_gateway_core::membership::Role;

#[derive(Clone)]
pub(super) struct Roles {
    owner: Target,
    home: std::sync::Arc<Directory>,
}

impl picker::Membership for Roles {
    fn installation(&self) -> &[Directory] {
        std::slice::from_ref(self.home.as_ref())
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

pub(super) fn operator(db: Credentials, live: Host, owner: Target, workspace: &Path) -> Operator {
    let home = Directory::pin(&env::current_dir().unwrap()).unwrap();
    let mut operator = Operator::new(
        db,
        live,
        Roles {
            owner,
            home: home.into(),
        },
    );
    operator.protect(&[workspace.join("Private")]).unwrap();
    // A restart carries no approval, even with a retained folder record.
    assert!(operator.withdraw(owner).is_err());
    operator
}

type Session = (projects::Browser, personal::Owner, Credential);

pub(super) fn exercise(
    (browser, owner, alice): Session,
    store: &ProjectStore,
    admin: &ProjectAdmin,
    person: vis_crypto::genesis::HumanId,
    post: &std::sync::mpsc::Receiver<crate::server::test_login::Post>,
    tickets: &[String],
) -> (Session, crate::store::project_admin::FolderRecord) {
    let list = post.recv_timeout(WAIT).unwrap();
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&list.proof).unwrap(),
        json!({"hostFolders":true})
    );
    let parties = owner.parties(&browser.gateway);
    let op = &browser.operator;
    let client = || Client {
        authority: op.authority(),
        credential: &alice,
        target: owner.target,
        parties: &parties,
    };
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
    assert!(Folders::new(&op.picker(), client(), &["Private"]).is_err());
    let folders = Folders::new(&op.picker(), client(), &["Reports"]).unwrap();
    assert!(
        folders
            .dispatch(&op.picker(), other(), &list.proof, |_| panic!("member"))
            .is_err()
    );
    folders
        .dispatch(&op.picker(), client(), &list.proof, |value| {
            assert_eq!(value, json!({"folders":["Reports"]}));
            list.accepted
                .send(serde_json::to_vec(&json!({"value":value,"next":tickets[0]})).unwrap())
                .unwrap();
        })
        .unwrap();

    let prepare = |name| {
        admin
            .prepare_folder(
                person,
                std::fs::File::open(browser.workspace.join(name)).unwrap(),
            )
            .unwrap()
    };
    let wrong = prepare("Unlisted");
    let offer = prepare("Reports");
    let request = post.recv_timeout(WAIT).unwrap();
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
        json!({"chooseFolder":"Reports"})
    );
    assert!(
        folders
            .bind(&op.picker(), other(), &request.proof, |_| panic!("member"))
            .is_err()
    );
    let (browser, owner, alice, folders, record) = tokio::runtime::Handle::current()
        .block_on(store.call(move |mut requests| {
            let mut browser = browser;
            let op = &mut browser.operator;
            let parties = owner.parties(&browser.gateway);
            macro_rules! client {
                () => {
                    Client {
                        authority: op.authority(),
                        credential: &alice,
                        target: owner.target,
                        parties: &parties,
                    }
                };
            }
            let project = offer.project().to_owned();
            assert!(
                requests
                    .bind_selected(wrong, &folders, &op.picker(), client!(), &request.proof)
                    .is_err()
            );
            let (pin, record) =
                requests.bind_selected(offer, &folders, &op.picker(), client!(), &request.proof)?;
            for action in [Action::Write, Action::Execute] {
                assert!(
                    requests
                        .perform(&client!(), &project, &pin, action, || panic!(
                            "read-only folder"
                        ))
                        .is_err()
                );
            }
            let analytics = env::current_dir().unwrap().join("shared/analytics");
            let nested = browser.workspace.join("Reports/nested");
            assert!(requests.has_root(&project));
            assert!(requests.has_root(projects::ANALYTICS));
            let pending = requests
                .file_size(client!(), &project, &pin, "proof.txt")?
                .preview(&mut requests, client!())?;
            std::fs::rename(&analytics, &nested).unwrap();
            assert!(
                pending
                    .publish(&mut requests, client!(), |_| panic!("overlap"))
                    .is_err()
            );
            assert!(!requests.has_root(&project));
            assert!(
                requests
                    .file_size(client!(), &project, &pin, "proof.txt")
                    .is_err()
            );
            assert!(!requests.has_root(projects::ANALYTICS));
            std::fs::rename(&nested, &analytics).unwrap();
            assert!(requests.has_root(projects::ANALYTICS));
            let bob = Client {
                authority: op.authority(),
                credential: &browser.current,
                target: browser.target,
                parties: &Parties {
                    gateway: &browser.gateway,
                    human: &browser.human,
                    client: &browser.client,
                },
            };
            assert!(
                requests
                    .file_size(bob, &project, &pin, "proof.txt")
                    .is_err()
            );
            let size = requests.file_size(client!(), &project, &pin, "proof.txt")?;
            size.preview(&mut requests, client!())?
                .publish(&mut requests, client!(), |text| {
                    assert_eq!(text, "Owner report")
                })?;
            let stale = requests
                .file_size(client!(), &project, &pin, "proof.txt")?
                .preview(&mut requests, client!())?;
            op.withdraw(owner.target).unwrap();
            assert!(
                stale
                    .publish(&mut requests, client!(), |_| panic!("withdrawn preview"))
                    .is_err()
            );
            assert!(
                requests
                    .file_size(client!(), &project, &pin, "proof.txt")
                    .is_err()
            );
            Ok((browser, owner, alice, folders, record))
        }))
        .unwrap();
    request
        .accepted
        .send(serde_json::to_vec(&json!({"value":true,"next":tickets[1]})).unwrap())
        .unwrap();
    let op = &browser.operator;
    let parties = owner.parties(&browser.gateway);
    let client = Client {
        authority: op.authority(),
        credential: &alice,
        target: owner.target,
        parties: &parties,
    };
    let request = post.recv_timeout(WAIT).unwrap();
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
        json!({"hostFolders":true})
    );
    assert!(
        folders
            .dispatch(&op.picker(), client, &request.proof, |_| panic!(
                "withdrawn"
            ))
            .is_err()
    );
    request
        .accepted
        .send(serde_json::to_vec(&json!({"value":{"denied":true},"next":tickets[2]})).unwrap())
        .unwrap();
    ((browser, owner, alice), record)
}

type OwnerSession = (Operator, personal::Owner, History, Credential);

pub(super) fn resume(
    (op, owner, gateway, alice): OwnerSession,
    record: crate::store::project_admin::FolderRecord,
    workspace: &Path,
    post: &std::sync::mpsc::Receiver<crate::server::test_login::Post>,
    tickets: [&str; 2],
) -> OwnerSession {
    use crate::store::{backend::Backend, project_admin::Right};
    use std::fs::File;
    let home = env::current_dir().unwrap();
    let rt = tokio::runtime::Handle::current();
    let (store, mut admin, worker) = rt
        .block_on(ProjectAdmin::fixture(
            Backend::SqliteMemory,
            home.join("shared"),
            owner.target.gateway,
        ))
        .unwrap();
    rt.block_on(admin.protect_personal(File::open(home.join("projects")).unwrap()))
        .unwrap();
    let project = record.project().to_owned();
    let reports = workspace.join("Reports");
    let other = workspace.join("Unlisted");
    assert!(
        admin
            .reoffer_folder(&record, owner.person, File::open(&other).unwrap())
            .is_err()
    );
    let offer = admin
        .reoffer_folder(&record, owner.person, File::open(&reports).unwrap())
        .unwrap();
    assert_eq!(offer.project(), project);
    // A changed device or ancestor must fail before any right is installed.
    let mut invalid = Vec::new();
    for field in ["client", "chain", "gateway"] {
        let mut changed = serde_json::to_value(&record).unwrap();
        let byte = if field == "chain" {
            &mut changed[field][0][0]
        } else {
            &mut changed[field][0]
        };
        *byte = json!(byte.as_u64().unwrap() ^ 1);
        let wrong = serde_json::from_value(changed).unwrap();
        invalid.push(
            admin
                .reoffer_folder(&wrong, owner.person, File::open(&reports).unwrap())
                .unwrap(),
        );
    }
    let parties = owner.parties(&gateway);
    let client = || Client {
        authority: op.authority(),
        credential: &alice,
        target: owner.target,
        parties: &parties,
    };
    let folders = Folders::new(&op.picker(), client(), &["Reports"]).unwrap();
    let list = post.recv_timeout(WAIT).unwrap();
    folders
        .dispatch(&op.picker(), client(), &list.proof, |value| {
            assert_eq!(value, json!({"folders":["Reports"]}));
            list.accepted
                .send(serde_json::to_vec(&json!({"value":value,"next":tickets[0]})).unwrap())
                .unwrap();
        })
        .unwrap();
    let choose = post.recv_timeout(WAIT).unwrap();
    let next = tickets[1].to_owned();
    let original = project.clone();
    let session = rt
        .block_on(store.call(move |mut requests| {
            let parties = owner.parties(&gateway);
            let client = || Client {
                authority: op.authority(),
                credential: &alice,
                target: owner.target,
                parties: &parties,
            };
            for wrong in invalid {
                assert!(
                    requests
                        .bind_selected(wrong, &folders, &op.picker(), client(), &choose.proof)
                        .is_err()
                );
                assert!(!requests.has_root(&original));
            }
            let (pin, renewed) =
                requests.bind_selected(offer, &folders, &op.picker(), client(), &choose.proof)?;
            assert_eq!(renewed, record);
            assert!(
                requests
                    .perform(&client(), &original, &pin, Action::Write, || panic!(
                        "write"
                    ))
                    .is_err()
            );
            requests
                .file_size(client(), &original, &pin, "proof.txt")?
                .preview(&mut requests, client())?
                .publish(&mut requests, client(), |text| {
                    assert_eq!(text, "Owner report");
                    choose
                        .accepted
                        .send(serde_json::to_vec(&json!({"value":true,"next":next})).unwrap())
                        .unwrap();
                })?;
            Ok((op, owner, gateway, alice))
        }))
        .unwrap();
    assert!(
        rt.block_on(admin.grant(session.1.person, &project, vec![(Right::Write, u64::MAX)]))
            .is_err()
    );
    drop((store, admin));
    worker.join().unwrap();
    session
}
