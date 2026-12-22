//! Reuse the browser's real login on the project worker. Only the test
//! operator binds directories and grants or withdraws access.
use super::*;
use crate::{
    client_proof::{authority::Client, credentials::Credential},
    identity_files::bootstrap::personal::Files,
    server::test_login::Post,
    store::{
        backend::Backend,
        project_admin::{
            ProjectAdmin,
            Right::*,
            note_share::{
                invitation::{Action as Invite, Reply as Decision},
                tests::{PUBLICATION, Pair},
            },
            picker::{Picker, Query, Reply},
        },
    },
};
use std::{
    fs::{self, File},
    os::unix::fs::DirBuilderExt,
    sync::mpsc::Receiver,
};
use vis_crypto::genesis::HumanId;

const ANALYTICS: &str = "11111111-2222-4333-8444-555555555555";

pub(super) struct Browser {
    pub authority: Authority<Host>,
    pub current: Credential,
    pub target: Target,
    pub gateway: History,
    pub human: History,
    pub client: History,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields, rename_all = "lowercase")]
enum Action {
    Save(String),
    Preview(String),
    Review(String),
    Cancel(String),
    Send(String),
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    project: String,
    action: Action,
}

pub(super) fn exercise(
    (browser, owner, alice): (Browser, personal::Owner, Credential),
    person: HumanId,
    files: Files,
    create: Post,
    response: Vec<u8>,
    post: &Receiver<Post>,
    tickets: &[String],
) {
    let home = env::current_dir().unwrap();
    let fixture = home.join("shared");
    for path in [
        &fixture,
        &fixture.join("council"),
        &fixture.join("analytics"),
    ] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    fs::write(fixture.join("analytics/report.txt"), "42").unwrap();
    let rt = tokio::runtime::Handle::current();
    let (store, mut admin, worker) = rt
        .block_on(ProjectAdmin::fixture(
            Backend::SqliteMemory,
            fixture.clone(),
            browser.target.gateway,
        ))
        .unwrap();
    let owner_pin = files.owner_pin();
    let session = serde_json::from_slice::<serde_json::Value>(&response).unwrap()["sessions"][0]
        .as_str()
        .unwrap()
        .to_owned();
    let own = rt.block_on(async {
        admin
            .protect_personal(File::open(home.join("projects")).unwrap())
            .await
            .unwrap();
        admin
            .bind_root(ANALYTICS, File::open(fixture.join("analytics")).unwrap())
            .await
            .unwrap();
        let own = admin.bind_personal(files).await.unwrap();
        admin
            .grant(person, &own, vec![(Read, u64::MAX), (Write, u64::MAX)])
            .await
            .unwrap();
        own
    });
    let publication = rt
        .block_on(admin.grant(
            person,
            PUBLICATION,
            vec![(Read, u64::MAX), (Share, u64::MAX)],
        ))
        .unwrap();
    let reader = owner.reader(&browser.authority, &browser.gateway, &alice);
    assert_ne!(reader.person, person);
    assert_ne!(reader.project, own);
    let mut pair = Pair::new(
        &home,
        person,
        owner_pin,
        own.clone(),
        session,
        publication,
        reader,
    );
    let mut browser = browser;
    let mut picker = Picker::default();
    rt.block_on(admin.grant(person, ANALYTICS, vec![(Read, u64::MAX)]))
        .unwrap();
    // Discover the shared file under the same grant used to read it.
    browser = rt
        .block_on(store.call(move |mut requests| {
            let parties = Parties {
                gateway: &browser.gateway,
                human: &browser.human,
                client: &browser.client,
            };
            let caller = || Client {
                authority: &browser.authority,
                credential: &browser.current,
                target: browser.target,
                parties: &parties,
            };
            let mut listing = Picker::default();
            let selection = listing.select(&mut requests, caller(), ANALYTICS)?;
            let mut page: serde_json::Value = serde_json::from_slice(&response).unwrap();
            listing.request(
                &mut requests,
                caller(),
                ANALYTICS,
                &selection,
                Query::Search(""),
                |reply| {
                    let Reply::Names(paths) = reply else {
                        panic!("expected a listing")
                    };
                    assert_eq!(paths, ["report.txt"]);
                    page["recipient"] = json!("Alice");
                    page["shared"] =
                        json!({"project":ANALYTICS,"name":"Analytics","path":paths[0]});
                    create
                        .accepted
                        .send(serde_json::to_vec(&page).unwrap())
                        .unwrap();
                },
            )?;
            Ok(browser)
        }))
        .unwrap();
    let mut unselected = None;
    for step in 0..10 {
        if step == 3 {
            unselected = Some(invitations(
                &mut pair, &browser, &owner, &alice, post, tickets,
            ));
        }
        let request = post.recv_timeout(WAIT).unwrap();
        let input: Request = serde_json::from_slice(&request.proof).unwrap();
        if step == 7 {
            rt.block_on(admin.withdraw(person, ANALYTICS)).unwrap();
        }
        let next = match step {
            0..=2 => Some(tickets[step + 1].clone()),
            9 => None,
            _ => Some(tickets[step + 9].clone()),
        };
        let personal = own.clone();
        let result = rt
            .block_on(store.call(move |mut requests| {
                let parties = Parties {
                    gateway: &browser.gateway,
                    human: &browser.human,
                    client: &browser.client,
                };
                let caller = || Client {
                    authority: &browser.authority,
                    credential: &browser.current,
                    target: browser.target,
                    parties: &parties,
                };
                let project = input.project.as_str();
                let query = match &input.action {
                    Action::Review(path) => {
                        assert!(matches!(step, 3 | 5));
                        if step == 3 {
                            let mut expired = String::new();
                            pair.review(&mut requests, caller(), project, path, |ticket, _| {
                                expired = ticket.to_owned()
                            })?;
                            pair.expire_source();
                            assert!(
                                pair.send(&mut requests, caller(), project, &expired)
                                    .is_err()
                            );
                        }
                        pair.review(&mut requests, caller(), project, path, |ticket, text| {
                            request
                                .accepted
                                .send(
                                    serde_json::to_vec(
                                        &json!({"next":next,"value":{"ticket":ticket,"text":text}}),
                                    )
                                    .unwrap(),
                                )
                                .unwrap()
                        })?;
                        return Ok((browser, picker, pair));
                    }
                    Action::Cancel(ticket) => {
                        assert_eq!(step, 4);
                        pair.cancel(ticket)?;
                        assert!(pair.send(&mut requests, caller(), project, ticket).is_err());
                        request
                            .accepted
                            .send(
                                serde_json::to_vec(
                                    &json!({"next":next,"value":{"cancelled":true}}),
                                )
                                .unwrap(),
                            )
                            .unwrap();
                        return Ok((browser, picker, pair));
                    }
                    Action::Send(ticket) => {
                        assert_eq!(step, 6);
                        pair.send(&mut requests, caller(), project, ticket)?;
                        assert!(pair.send(&mut requests, caller(), project, ticket).is_err());
                        request
                            .accepted
                            .send(
                                serde_json::to_vec(&json!({"next":next,"value":{"sent":true}}))
                                    .unwrap(),
                            )
                            .unwrap();
                        return Ok((browser, picker, pair));
                    }
                    Action::Save(text) => Query::SaveNote(text),
                    Action::Preview(path) => Query::Preview(path),
                };
                let mut answer = Some(request.accepted);
                let run = || {
                    let id = picker.select(&mut requests, caller(), project)?;
                    if step == 1 {
                        assert!(
                            picker
                                .request(
                                    &mut requests,
                                    caller(),
                                    project,
                                    &id,
                                    Query::SaveNote("forbidden"),
                                    |_| panic!("read-only write")
                                )
                                .is_err()
                        );
                    }
                    picker.request(&mut requests, caller(), project, &id, query, |reply| {
                        let value = match reply {
                            Reply::Saved(name) => json!({"saved":name}),
                            Reply::Preview(text) => json!({"text":text}),
                            _ => panic!("unexpected project result"),
                        };
                        answer
                            .take()
                            .unwrap()
                            .send(serde_json::to_vec(&json!({"value":value,"next":next})).unwrap())
                            .unwrap();
                    })
                };
                if step == 7 {
                    assert_eq!(project, ANALYTICS);
                    assert!(run().is_err());
                    answer
                        .take()
                        .unwrap()
                        .send(serde_json::to_vec(&json!({"value":null,"next":next})).unwrap())
                        .unwrap();
                } else {
                    assert_eq!(project, if step == 1 { ANALYTICS } else { &personal });
                    run()?;
                }
                Ok((browser, picker, pair))
            }))
            .unwrap();
        (browser, picker, pair) = result;
    }
    assert_eq!(fs::read_dir(fixture.join("analytics")).unwrap().count(), 1);
    let request = post.recv_timeout(WAIT).unwrap();
    assert_eq!(request.proof, br#"{"open":true}"#);
    rt.block_on(store.call(move |mut requests| {
        let p = Parties {
            gateway: &browser.gateway,
            human: &browser.human,
            client: &browser.client,
        };
        assert!(
            pair.read(
                &mut requests,
                Client {
                    authority: &browser.authority,
                    credential: &browser.current,
                    target: browser.target,
                    parties: &p
                },
                |_| panic!("sender must not read as recipient")
            )
            .is_err()
        );
        let parties = owner.parties(&browser.gateway);
        let client = |credential| Client {
            authority: &browser.authority,
            credential,
            target: owner.target,
            parties: &parties,
        };
        assert!(
            pair.read(&mut requests, client(&browser.current), |_| panic!(
                "wrong login"
            ))
            .is_err()
        );
        assert!(
            pair.read_as(
                &mut requests,
                client(&alice),
                &unselected.unwrap(),
                |_| panic!("unselected session")
            )
            .is_err()
        );
        pair.read(&mut requests, client(&alice), |bytes| {
            assert_eq!(bytes, b"Result 42");
            request
                .accepted
                .send(
                    serde_json::to_vec(&json!({"text":String::from_utf8(bytes).unwrap()})).unwrap(),
                )
                .unwrap();
        })?;
        pair.remove_reader();
        assert!(
            pair.read(&mut requests, client(&alice), |_| panic!("removed reader"))
                .is_err()
        );
        pair.rejoin_reader();
        assert!(
            pair.read(&mut requests, client(&alice), |_| panic!("rejoined reader"))
                .is_err()
        );
        assert!(
            pair.invitation(
                &Client {
                    authority: &browser.authority,
                    credential: &browser.current,
                    target: browser.target,
                    parties: &p
                },
                Invite::Status
            )
            .is_err()
        );
        Ok(())
    }))
    .unwrap();
    drop((store, admin));
    worker.join().unwrap();
}

// Both browser connections rotate their own tickets. No browser receives
// the other person's routing information or chooses a session for them.
fn invitations(
    pair: &mut Pair,
    browser: &Browser,
    owner: &personal::Owner,
    alice: &Credential,
    post: &Receiver<Post>,
    tickets: &[String],
) -> String {
    let p = Parties {
        gateway: &browser.gateway,
        human: &browser.human,
        client: &browser.client,
    };
    let author = Client {
        authority: &browser.authority,
        credential: &browser.current,
        target: browser.target,
        parties: &p,
    };
    let peers = owner.parties(&browser.gateway);
    let reader = Client {
        authority: &browser.authority,
        credential: alice,
        target: owner.target,
        parties: &peers,
    };
    let receive = |body: serde_json::Value| {
        let request = post.recv_timeout(WAIT).unwrap();
        assert_eq!(
            serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
            body
        );
        move |value: serde_json::Value, index: usize| {
            request
                .accepted
                .send(serde_json::to_vec(&json!({"next":tickets[index],"value":value})).unwrap())
                .unwrap()
        }
    };
    assert!(pair.invitation(&reader, Invite::Invite).is_err());
    let mut previous = None;
    for (start, accept) in [(3, false), (7, true)] {
        let reply = receive(json!({"invite":true}));
        assert!(matches!(
            pair.invitation(&author, Invite::Invite).unwrap(),
            Decision::Pending
        ));
        assert!(pair.invitation(&author, Invite::Invite).is_err());
        assert!(pair.invitation(&author, Invite::Check).is_err());
        assert!(matches!(
            pair.invitation(&author, Invite::Status).unwrap(),
            Decision::Pending
        ));
        reply(json!(true), start + 3);
        let reply = receive(json!({"check":true}));
        let Decision::Ticket(stale, _) = pair.invitation(&reader, Invite::Check).unwrap() else {
            panic!("missing invitation")
        };
        let Decision::Ticket(ticket, choices) = pair.invitation(&reader, Invite::Check).unwrap()
        else {
            panic!("missing invitation")
        };
        assert_eq!(choices.len(), 2);
        let id = |name: &str| {
            choices
                .iter()
                .find(|(_, title)| title == name)
                .unwrap()
                .0
                .as_str()
        };
        let chosen = id("Report review");
        let other = id("Private plans");
        assert_ne!(chosen, other);
        assert!(
            pair.invitation(&reader, Invite::Decide(&stale, Some(chosen)))
                .is_err()
        );
        assert!(
            pair.invitation(&reader, Invite::Decide(&ticket, Some("unknown")))
                .is_err()
        );
        if let Some(old) = previous.as_deref() {
            assert!(
                pair.invitation(&reader, Invite::Decide(old, Some(chosen)))
                    .is_err()
            );
        }
        assert!(
            pair.invitation(&author, Invite::Decide(&ticket, Some(chosen)))
                .is_err()
        );
        let sessions: Vec<_> = choices
            .iter()
            .map(|(id, name)| json!({"id":id,"name":name}))
            .collect();
        reply(
            json!({"ticket":ticket,"from":"Bob","space":"Report","sessions":sessions}),
            start + 2,
        );
        let selected = accept.then_some(chosen);
        let reply = receive(json!({"ticket":ticket,"session":selected}));
        let decision = pair
            .invitation(&reader, Invite::Decide(&ticket, selected))
            .unwrap();
        assert!(matches!(
            (decision, accept),
            (Decision::Joined, true) | (Decision::Declined, false)
        ));
        assert!(
            pair.invitation(&reader, Invite::Decide(&ticket, Some(chosen)))
                .is_err()
        );
        reply(json!(true), if accept { 18 } else { 8 });
        let reply = receive(json!({"status":true}));
        let status = pair.invitation(&author, Invite::Status).unwrap();
        assert!(matches!(
            (status, accept),
            (Decision::Joined, true) | (Decision::Declined, false)
        ));
        reply(json!(if accept { "joined" } else { "declined" }), start + 4);
        if accept {
            pair.assert_selected(chosen, other);
            return other.to_owned();
        }
        previous = Some(ticket);
    }
    unreachable!()
}
