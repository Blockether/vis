//! Reuse the browser's real login on the project worker. Only the test
//! operator binds directories and grants or withdraws access.
mod provider;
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
            picker::{Picker, Query, TextFormat, files::Files as ProjectFiles},
            sharing::{Manager, Offer as ProjectOffer},
        },
    },
};
use std::{
    fs::{self, File},
    os::unix::fs::DirBuilderExt,
    sync::mpsc::Receiver,
};
use vis_crypto::genesis::HumanId;
use vis_gateway_core::council::artifact::Descriptor;

fn attachment(file: &Descriptor, bytes: &[u8]) -> serde_json::Value {
    json!({"filename":file.name(), "media_type":file.media_type(),
        "version":file.revision().get(), "size":file.size(),
        "base64":vis_codec::base64::base64_encode(bytes)})
}

pub(super) const ANALYTICS: &str = "11111111-2222-4333-8444-555555555555";

pub(super) struct Browser {
    pub member: personal::Member,
    pub operator: folders::Operator,
    pub workspace: PathBuf,
    pub current: Credential,
    pub label: String,
    pub target: Target,
    pub gateway: History,
    pub human: History,
    pub client: History,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields, rename_all = "lowercase")]
enum Action {
    Review(String),
    Cancel(String),
    Send(Consent),
    Revoke(String),
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields, rename_all = "camelCase")]
struct Consent {
    ticket: String,
    allow_check: bool,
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
) -> crate::store::project_admin::FolderRecord {
    let mut record = None;
    let home = env::current_dir().unwrap();
    let fixture = home.join("shared");
    for path in [
        &home.join("managed"),
        &fixture,
        &fixture.join("council"),
        &fixture.join("analytics"),
    ] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    fs::write(fixture.join("analytics/baseline.txt"), "35").unwrap();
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
    let session =
        serde_json::from_slice::<serde_json::Value>(&response).unwrap()["sessions"][0]["id"]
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
    let reader = owner.reader(browser.operator.authority(), &browser.gateway, &alice);
    assert_ne!(reader.person, person);
    let manager_id = reader.person;
    assert_ne!(reader.project, own);
    let until = crate::server::wall_ms() + 300_000;
    let offer = ProjectOffer {
        project: ANALYTICS.into(),
        recipient: person,
        until,
        mandate: rt
            .block_on(admin.appoint(
                reader.person,
                ANALYTICS,
                until,
                vec![(Read, until), (Share, until)],
            ))
            .unwrap(),
    };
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
    let mut project_files = ProjectFiles::new(
        &Client {
            authority: browser.operator.authority(),
            credential: &browser.current,
            target: browser.target,
            parties: &Parties {
                gateway: &browser.gateway,
                human: &browser.human,
                client: &browser.client,
            },
        },
        &own,
        ANALYTICS,
        "Analytics",
        "Alice",
    );
    let mut page: serde_json::Value = serde_json::from_slice(&response).unwrap();
    page["recipient"] = json!("Alice");
    create
        .accepted
        .send(serde_json::to_vec(&page).unwrap())
        .unwrap();
    personal::show_history(
        post.recv_timeout(WAIT).unwrap(),
        Client {
            authority: browser.operator.authority(),
            credential: &browser.current,
            target: browser.target,
            parties: &Parties {
                gateway: &browser.gateway,
                human: &browser.human,
                client: &browser.client,
            },
        },
        &browser.member,
        &tickets[0],
    );
    let mandate = offer.mandate.clone();
    let mut manager = Manager::new(
        offer,
        &Client {
            authority: browser.operator.authority(),
            credential: &alice,
            target: owner.target,
            parties: &owner.parties(&browser.gateway),
        },
    );
    let mut preview = None;
    let mut owner = owner;
    let mut alice = alice;
    let mut unselected: Option<String> = None;
    // Both initial previews use the selection from the same authorized listing.
    const BASELINE: usize = 12;
    const PREPARE: usize = 13;
    const REDEEM: usize = 14;
    for (position, step) in [
        0, BASELINE, 1, PREPARE, REDEEM, 2, 3, 4, 5, 6, 7, 5, 6, 7, 10, 11, 8, 9,
    ]
    .into_iter()
    .enumerate()
    {
        let revoked = position == 10;
        if step == 7 {
            let request = post.recv_timeout(WAIT).unwrap();
            let link = pair.joined_space().to_owned();
            let visit = |request: Post,
                         pair: &mut Pair,
                         browser: &Browser,
                         owner: &personal::Owner,
                         alice: &Credential,
                         index: usize,
                         allowed: bool| {
                let body: serde_json::Value = serde_json::from_slice(&request.proof).unwrap();
                let selected = body["session"].as_str().unwrap();
                assert_eq!(body, json!({"visit":link,"session":selected}));
                let peers = owner.parties(&browser.gateway);
                let reader = Client {
                    authority: browser.operator.authority(),
                    credential: alice,
                    target: owner.target,
                    parties: &peers,
                };
                assert!(
                    pair.invitation(&reader, Invite::Visit("unknown", selected))
                        .is_err()
                );
                assert!(
                    pair.invitation(&reader, Invite::Visit(&link, "unknown"))
                        .is_err()
                );
                let result = pair.invitation(&reader, Invite::Visit(&link, selected));
                if allowed {
                    assert!(matches!(result, Ok(Decision::Joined)));
                } else {
                    assert!(result.is_err());
                }
                request
                    .accepted
                    .send(
                        serde_json::to_vec(&json!({"next":tickets[index],"value":allowed}))
                            .unwrap(),
                    )
                    .unwrap();
            };
            if revoked {
                visit(request, &mut pair, &browser, &owner, &alice, 24, true);
                visit(
                    post.recv_timeout(WAIT).unwrap(),
                    &mut pair,
                    &browser,
                    &owner,
                    &alice,
                    25,
                    true,
                );
            } else {
                visit(request, &mut pair, &browser, &owner, &alice, 31, true);
            }
            let request = post.recv_timeout(WAIT).unwrap();
            assert_eq!(request.proof, br#"{"open":true}"#);
            let next = tickets[if revoked { 27 } else { 32 }].clone();
            let expires_at = pair.check_expiry();

            let clock = rt.clone();
            let calls = std::sync::Arc::<std::sync::atomic::AtomicUsize>::default();
            let counter = calls.clone();
            let config = home.clone();
            let other = unselected.clone().unwrap();
            let unlinked = other.clone();
            (browser, owner, alice, pair) = rt
                .block_on(store.call(move |mut requests| {
                    let p = Parties {
                        gateway: &browser.gateway,
                        human: &browser.human,
                        client: &browser.client,
                    };
                    assert!(
                        pair.read(
                            &mut requests,
                            Client {
                                authority: browser.operator.authority(),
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
                        authority: browser.operator.authority(),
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
                        pair.read_as(&mut requests, client(&alice), &other, |_| panic!(
                            "unselected session"
                        ))
                        .is_err()
                    );
                    let provider = provider::Provider::new(&config, owner.target, counter);
                    pair.open_note(&mut requests, client(&alice), |bytes,sessions,delivery,open,file| {
                        assert_eq!(sessions.len(),2);
                        assert!(!sessions.contains(&other));
                        assert_eq!(file.media_type(), "text/markdown");
                        assert_eq!(bytes, b"Account activations: 42 (35 + 7)");
                        request
                            .accepted
                            .send(
                                serde_json::to_vec(
                                    &json!({"attachment":attachment(file,&bytes),"sessions":sessions,"delivery":delivery,"openId":open,"expires_at":expires_at,"next":next}),
                                )
                                .unwrap(),
                            )
                            .unwrap();
                    })?;
                    assert_eq!(provider.calls(), 0);
                    Ok((browser, owner, alice, pair))
                }))
                .unwrap();
            if revoked {
                let withdrawal = post.recv_timeout(WAIT).unwrap();
                let Request {
                    project,
                    action: Action::Revoke(key),
                } = serde_json::from_slice(&withdrawal.proof).unwrap()
                else {
                    panic!("expected revocation")
                };
                let p = Parties {
                    gateway: &browser.gateway,
                    human: &browser.human,
                    client: &browser.client,
                };
                let bob = || Client {
                    authority: browser.operator.authority(),
                    credential: &browser.current,
                    target: browser.target,
                    parties: &p,
                };
                let peers = owner.parties(&browser.gateway);
                let reader = Client {
                    authority: browser.operator.authority(),
                    credential: &alice,
                    target: owner.target,
                    parties: &peers,
                };
                assert!(pair.revoke_check(reader, &project, &key).is_err());
                assert!(pair.revoke_check(bob(), ANALYTICS, &key).is_err());
                assert!(pair.revoke_check(bob(), &project, "stale").is_err());
                assert!(pair.check_expiry().is_some());
                pair.revoke_check(bob(), &project, &key).unwrap();
                assert!(pair.check_expiry().is_none());
                assert!(pair.revoke_check(bob(), &project, &key).is_err());
                withdrawal
                    .accepted
                    .send(
                        serde_json::to_vec(&json!({"next":tickets[28],"value":{"revoked":true}}))
                            .unwrap(),
                    )
                    .unwrap();
            }
            let check = post.recv_timeout(WAIT).unwrap();
            #[derive(serde::Deserialize)]
            #[serde(deny_unknown_fields, rename_all = "camelCase")]
            struct Check {
                delivery: String,
                open_id: String,
            }
            let Check { delivery, open_id } = serde_json::from_slice(&check.proof).unwrap();
            let reply_key = tickets[if revoked { 30 } else { 33 }].clone();
            let config = home.clone();
            let runtime = rt.clone();
            let counter = calls.clone();
            (browser, owner, alice, pair) = rt.block_on(store.call(move |mut requests| {
                use std::sync::atomic::Ordering::SeqCst;
                let parties = owner.parties(&browser.gateway);
                let client = |credential| Client {
                    authority: browser.operator.authority(), credential, target: owner.target, parties: &parties,
                };
                if revoked {
                    assert!(runtime.block_on(pair.check_report(&mut requests,client(&alice),&config,(&delivery,&open_id),|_| panic!("revoked grant"))).is_err());
                    pair.read(&mut requests,client(&alice),|bytes|assert_eq!(bytes,b"Account activations: 42 (35 + 7)"))?;
                    assert_eq!(counter.load(SeqCst),0);
                    check.accepted.send(serde_json::to_vec(&json!({"next":reply_key,"value":null})).unwrap()).unwrap();
                    return Ok((browser, owner, alice, pair));
                }
                for (login, id, key) in [
                    (&browser.current, delivery.as_str(), open_id.as_str()),
                    (&alice, "wrong delivery", &open_id),
                    (&alice, &delivery, "wrong open"),
                ] {
                    assert!(runtime.block_on(pair.check_report(&mut requests,client(login),&config,(id,key),|_| panic!("wrong grant"))).is_err());
                }
                assert_eq!(counter.load(SeqCst),0);
                runtime.block_on(pair.check_report(&mut requests,client(&alice),&config,(&delivery,&open_id),|count| {
                    assert_eq!(counter.load(SeqCst),0);
                    check.accepted.send(serde_json::to_vec(&json!({
                        "next":reply_key,"value":{"activations":count,"model_calls":counter.load(SeqCst)}
                    })).unwrap()).unwrap();
                }))?;
                assert!(runtime.block_on(pair.check_report(&mut requests,client(&alice),&config,(&delivery,&open_id),|_| panic!("replayed grant"))).is_err());
                Ok((browser, owner, alice, pair))
            })).unwrap();
            if revoked {
                continue;
            }
            let mut first = None;
            for index in 0..2 {
                // Alice opens her Personal session, then resumes it after using the linked project.
                personal::show_history(
                    post.recv_timeout(WAIT).unwrap(),
                    Client {
                        authority: browser.operator.authority(),
                        credential: &alice,
                        target: owner.target,
                        parties: &owner.parties(&browser.gateway),
                    },
                    &owner.policy(),
                    &tickets[64 + index],
                );
                let alternate = unlinked.clone();
                let reply_key = tickets[34 + index].clone();
                let clock = clock.clone();
                let calls = calls.clone();
                let ask = post.recv_timeout(WAIT).unwrap();
                #[derive(serde::Deserialize)]
                #[serde(deny_unknown_fields)]
                struct Ask {
                    session: String,
                    question: String,
                    delivery: String,
                    open: String,
                }
                #[derive(serde::Deserialize)]
                #[serde(deny_unknown_fields)]
                struct Message {
                    ask: Ask,
                }
                let Message {
                    ask:
                        Ask {
                            session,
                            question,
                            delivery,
                            open,
                        },
                } = serde_json::from_slice(&ask.proof).unwrap();
                if index == 0 {
                    assert_ne!(session, pair.primary_session());
                    first = Some((session.clone(), delivery.clone()));
                } else {
                    assert_eq!(session, pair.primary_session());
                    assert_eq!(delivery, first.as_ref().unwrap().1);
                }
                let secondary = first.as_ref().unwrap().0.clone();
                let config = home.clone();
                (browser, owner, alice, pair) = rt
                    .block_on(store.call(move |mut requests| {
                        let p = Parties {
                            gateway: &browser.gateway,
                            human: &browser.human,
                            client: &browser.client,
                        };
                        let parties = owner.parties(&browser.gateway);
                        let client = |credential| Client {
                            authority: browser.operator.authority(),
                            credential,
                            target: owner.target,
                            parties: &parties,
                        };
                        let provider = provider::Provider::new(&config, owner.target, calls);
                        let model = (&provider.access, &provider.pin);
                        let input = (
                            session.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            open.as_str(),
                        );
                        let denied = |_| panic!("unexpected agent reply");
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&browser.current),
                                    input,
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    (&alternate, &question, &delivery, &open),
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    (&session, " ", &delivery, &open),
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    (&session, &question, "old-delivery", &open),
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert_eq!(provider.calls(), index);
                        let other = if index == 0 {
                            pair.primary_session().to_owned()
                        } else {
                            secondary.clone()
                        };
                        let before = [&session, &other].map(|id| pair.saved(id));
                        let mut delivered = String::new();
                        clock.block_on(pair.ask(
                            &mut requests,
                            client(&alice),
                            input,
                            model,
                            |text| {
                                delivered.clone_from(&text);
                                ask.accepted
                                    .send(
                                        serde_json::to_vec(&json!({"text":text,"next":reply_key}))
                                            .unwrap(),
                                    )
                                    .unwrap();
                            },
                        ))?;
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    input,
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert_eq!(provider.calls(), index + 1);
                        // Only the selected session keeps the exchange, and only once.
                        let asked = serde_json::to_string(&question).unwrap();
                        let after = pair.saved(&session);
                        assert_eq!(after.len(), before[0].len() + 1);
                        assert_eq!(after[..before[0].len()], before[0]);
                        assert!(after.last().unwrap().contains(&asked));
                        assert!(!delivered.is_empty());
                        assert!(after.last().unwrap().contains(&delivered));
                        assert_eq!(pair.saved(&other), before[1]);
                        if index == 0 {
                            return Ok((browser, owner, alice, pair));
                        }
                        let session = secondary;
                        let input = (
                            session.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            open.as_str(),
                        );
                        let mut fresh = String::new();
                        pair.open_note(&mut requests, client(&alice), |_, _, id, token, _| {
                            assert_eq!(id, delivery);
                            fresh = token.to_owned();
                        })?;
                        assert_ne!(open, fresh);
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    input,
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        let input = (
                            session.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            fresh.as_str(),
                        );
                        let before = pair.saved(&session).len();
                        pair.while_busy(&session, |pair| {
                            assert!(
                                clock
                                    .block_on(pair.ask(
                                        &mut requests,
                                        client(&alice),
                                        input,
                                        model,
                                        denied
                                    ))
                                    .is_err()
                            );
                        });
                        assert_eq!(provider.calls(), 2);
                        assert_eq!(pair.saved(&session).len(), before + 1);
                        pair.open_note(&mut requests, client(&alice), |_, _, _, token, _| {
                            fresh = token.to_owned();
                        })?;
                        let input = (
                            session.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            fresh.as_str(),
                        );
                        // A turn that starts during the model call blocks both save and reply.
                        let before = pair.saved(&session).len();
                        let start = pair.start_turn(&session);
                        let (result, ()) = clock.block_on(async {
                            tokio::join!(
                                pair.ask(&mut requests, client(&alice), input, model, denied),
                                provider.during(3, start)
                            )
                        });
                        assert!(result.is_err());
                        assert_eq!(provider.calls(), 3);
                        pair.finish_newest(&session);
                        let after = pair.saved(&session);
                        assert_eq!(after.len(), before + 1);
                        assert!(after.last().unwrap().contains("newer turn"));
                        pair.open_note(&mut requests, client(&alice), |_, _, _, token, _| {
                            fresh = token.to_owned();
                        })?;
                        let input = (
                            session.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            fresh.as_str(),
                        );
                        let space = pair.joined_space().to_owned();
                        let primary = pair.primary_session().to_owned();
                        pair.relink_destination(&session);
                        assert!(
                            pair.invitation(&client(&alice), Invite::Visit(&space, &session))
                                .is_err()
                        );
                        assert!(matches!(
                            pair.invitation(&client(&alice), Invite::Visit(&space, &primary)),
                            Ok(Decision::Joined)
                        ));
                        assert!(
                            clock
                                .block_on(pair.ask(
                                    &mut requests,
                                    client(&alice),
                                    input,
                                    model,
                                    denied
                                ))
                                .is_err()
                        );
                        assert_eq!(provider.calls(), 3);
                        pair.open_note(
                            &mut requests,
                            client(&alice),
                            |_, destinations, _, token, _| {
                                fresh = token.to_owned();
                                assert_eq!(destinations.len(), 1);
                                assert!(!destinations.contains(&session));
                            },
                        )?;
                        let input = (
                            primary.as_str(),
                            question.as_str(),
                            delivery.as_str(),
                            fresh.as_str(),
                        );
                        // Removal during the model call drops the answer.
                        let before = pair.saved(&primary);
                        let remove = pair.reader_removal();
                        let (result, ()) = clock.block_on(async {
                            tokio::join!(
                                pair.ask(&mut requests, client(&alice), input, model, denied),
                                provider.during(4, remove)
                            )
                        });
                        assert!(result.is_err());
                        assert_eq!(provider.calls(), 4);
                        assert_eq!(pair.saved(&primary), before);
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
                                    authority: browser.operator.authority(),
                                    credential: &browser.current,
                                    target: browser.target,
                                    parties: &p
                                },
                                Invite::Status
                            )
                            .is_err()
                        );
                        Ok((browser, owner, alice, pair))
                    }))
                    .unwrap();
            }
            visit(
                post.recv_timeout(WAIT).unwrap(),
                &mut pair,
                &browser,
                &owner,
                &alice,
                63,
                false,
            );
            personal::show_history(
                post.recv_timeout(WAIT).unwrap(),
                Client {
                    authority: browser.operator.authority(),
                    credential: &alice,
                    target: owner.target,
                    parties: &owner.parties(&browser.gateway),
                },
                &owner.policy(),
                &tickets[36],
            );
        }
        if step == BASELINE {
            (browser, project_files) =
                check_denials(&rt, &store, browser, project_files, post, &tickets[55..59]);
        }
        if matches!(step, BASELINE | 7 | 8 | 10 | 11) {
            let actions: &[(&str, usize)] = match step {
                BASELINE => &[
                    ("discover", 4),
                    ("manage", 3),
                    ("share", 8),
                    ("discover", 5),
                ],
                7 => &[("withdraw", 37), ("share", 41)],
                10 => &[("discover", 40)],
                11 => &[("withdraw", 46)],
                _ => &[("discover", 44)],
            };
            for &(command, index) in actions {
                if command == "manage" {
                    let (session, selected) = folders::exercise(
                        (browser, owner, alice),
                        &store,
                        &admin,
                        manager_id,
                        post,
                        &tickets[59..62],
                    );
                    (browser, owner, alice) = session;
                    assert!(record.replace(selected).is_none());
                }
                let request = post.recv_timeout(WAIT).unwrap();
                assert_eq!(
                    serde_json::from_slice::<serde_json::Value>(&request.proof).unwrap(),
                    json!({(command):true})
                );
                let next = tickets[index].clone();
                let mandate = mandate.clone();
                let change = move |mut requests: crate::store::project_admin::Requests<'_>| {
                    let peers = owner.parties(&browser.gateway);
                    let alice_client = || Client {
                        authority: browser.operator.authority(),
                        credential: &alice,
                        target: owner.target,
                        parties: &peers,
                    };
                    let p = Parties {
                        gateway: &browser.gateway,
                        human: &browser.human,
                        client: &browser.client,
                    };
                    let bob = || Client {
                        authority: browser.operator.authority(),
                        credential: &browser.current,
                        target: browser.target,
                        parties: &p,
                    };
                    let mut listing = Picker::default();
                    match command {
                        "discover" => {
                            project_files.dispatch(&mut requests, bob(), &request.proof, |value| {
                                request
                                    .accepted
                                    .send(
                                        serde_json::to_vec(&json!({"next":next,"value":value}))
                                            .unwrap(),
                                    )
                                    .unwrap();
                            });
                            return Ok((browser, owner, alice, preview, manager, project_files));
                        }
                        "manage" => {
                            assert!(requests.accept(bob(), ANALYTICS, &mandate).is_err());
                            let self_offer = ProjectOffer {
                                recipient: manager_id,
                                project: ANALYTICS.into(),
                                mandate: mandate.clone(),
                                until,
                            };
                            assert!(self_offer.accept(&mut requests, alice_client()).is_err());
                            assert!(manager.apply(&mut requests, bob(), &request.proof).is_err());
                            assert!(
                                manager
                                    .apply(&mut requests, alice_client(), &request.proof)?
                                    .is_none()
                            );
                            assert!(listing.select(&mut requests, bob(), ANALYTICS).is_err());
                        }
                        "share" => {
                            assert!(manager.apply(&mut requests, bob(), &request.proof).is_err());
                            let pin = manager
                                .apply(&mut requests, alice_client(), &request.proof)?
                                .unwrap();
                            assert!(
                                manager
                                    .apply(&mut requests, alice_client(), &request.proof)
                                    .is_err()
                            );
                            let selected = listing.select(&mut requests, bob(), ANALYTICS)?;
                            assert!(
                                listing
                                    .request(
                                        &mut requests,
                                        bob(),
                                        ANALYTICS,
                                        &selected,
                                        Query::SaveAttachment(TextFormat::Text, "forbidden"),
                                        |_| panic!("read-only write")
                                    )
                                    .is_err()
                            );
                            assert!(requests.execution(&bob(), ANALYTICS, &pin).is_err());
                            assert!(requests.revision(bob(), person, ANALYTICS).is_err());
                            preview = Some(
                                requests
                                    .file_size(bob(), ANALYTICS, &pin, "report.txt")?
                                    .preview(&mut requests, bob())?,
                            );
                        }
                        "withdraw" => {
                            assert!(manager.apply(&mut requests, bob(), &request.proof).is_err());
                            assert!(
                                manager
                                    .apply(&mut requests, alice_client(), &request.proof)?
                                    .is_some()
                            );
                            assert!(
                                preview
                                    .take()
                                    .unwrap()
                                    .publish(&mut requests, bob(), |_| panic!("stale preview"))
                                    .is_err()
                            );
                            listing.select(&mut requests, alice_client(), ANALYTICS)?;
                        }
                        _ => unreachable!(),
                    }
                    request
                        .accepted
                        .send(serde_json::to_vec(&json!({"next":next,"value":true})).unwrap())
                        .unwrap();
                    Ok((browser, owner, alice, preview, manager, project_files))
                };
                (browser, owner, alice, preview, manager, project_files) =
                    rt.block_on(store.call(change)).unwrap();
            }
        }
        if step == 3 {
            unselected = Some(invitations(
                &mut pair, &browser, &owner, &alice, post, tickets,
            ));
        }
        if step == BASELINE {
            (browser, project_files) =
                check_denials(&rt, &store, browser, project_files, post, &tickets[50..55]);
        }
        let request = post.recv_timeout(WAIT).unwrap();

        let next = match step {
            0 => Some(tickets[1].clone()),
            BASELINE => Some(tickets[47].clone()),
            1 => Some(tickets[48].clone()),
            PREPARE => Some(tickets[49].clone()),
            REDEEM => Some(tickets[6].clone()),
            2 => Some(tickets[7].clone()),
            5 if position == 11 => Some(tickets[29].clone()),
            3..=5 => Some(tickets[step + 17].clone()),
            6 => Some(tickets[if position == 9 { 26 } else { 38 }].clone()),
            7 => Some(tickets[39].clone()),
            10 => Some(tickets[42].clone()),
            11 => Some(tickets[43].clone()),
            8 => Some(tickets[45].clone()),
            _ => None,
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
                    authority: browser.operator.authority(),
                    credential: &browser.current,
                    target: browser.target,
                    parties: &parties,
                };
                let personal_request = serde_json::from_slice::<Request>(&request.proof)
                    .ok().filter(|input| input.project == personal);
                let Some(input) = personal_request else {
                    project_files.dispatch(&mut requests, caller(), &request.proof, |value| {
                        if matches!(step, 7 | 11) {
                            assert_eq!(value, json!({"denied":true}));
                        }
                        request.accepted.send(serde_json::to_vec(
                            &json!({"next":next,"value":value})
                        ).unwrap()).unwrap();
                    });
                    return Ok((browser, project_files, pair));
                };
                let project = input.project.as_str();

                match &input.action {
                    Action::Review(path) => {
                        assert!(matches!(step, 3 | 5));
                        if step == 3 {
                            let mut expired = String::new();
                            pair.review(&mut requests, caller(), project, path, |ticket, _, _| {
                                expired = ticket.to_owned()
                            })?;
                            pair.expire_source();
                            assert!(
                                pair.send(&mut requests, caller(), project, &expired,true)
                                    .is_err()
                            );
                        }
                        pair.review(&mut requests, caller(), project, path, |ticket, snapshot,expires_at| {
                            request
                                .accepted
                                .send(
                                    serde_json::to_vec(
                                        &json!({"next":next,"value":{"ticket":ticket,"attachment":attachment(snapshot.descriptor(),snapshot.bytes()),"check":{"provider":"Activation report","expires_at":expires_at}}}),
                                    )
                                    .unwrap(),
                                )
                                .unwrap()
                        })?;
                        Ok((browser, project_files, pair))
                    }
                    Action::Cancel(ticket) => {
                        assert_eq!(step, 4);
                        pair.cancel(ticket)?;
                        assert!(pair.send(&mut requests, caller(), project, ticket,true).is_err());
                        request
                            .accepted
                            .send(
                                serde_json::to_vec(
                                    &json!({"next":next,"value":{"cancelled":true}}),
                                )
                                .unwrap(),
                            )
                            .unwrap();
                        Ok((browser, project_files, pair))
                    }
                    Action::Revoke(_) => unreachable!(),
                    Action::Send(Consent{ticket,allow_check}) => {
                        assert_eq!(step, 6);
                        pair.send(&mut requests, caller(), project, ticket,*allow_check)?;
                        assert_eq!(pair.check_expiry().is_some(), *allow_check);
                        assert!(pair.send(&mut requests, caller(), project, ticket,true).is_err());
                        request
                            .accepted
                            .send(
                                serde_json::to_vec(&json!({"next":next,"value":{"sent":true}}))
                                    .unwrap(),
                            )
                            .unwrap();
                        Ok((browser, project_files, pair))
                    }
                }
            }))
            .unwrap();
        (browser, project_files, pair) = result;
    }
    let request = post.recv_timeout(WAIT).unwrap();
    let base = home.join("managed");
    let p = Parties {
        gateway: &browser.gateway,
        human: &browser.human,
        client: &browser.client,
    };
    let bob = || Client {
        authority: browser.operator.authority(),
        credential: &browser.current,
        target: browser.target,
        parties: &p,
    };
    let policy = owner.policy();
    for member in [&browser.member, &policy] {
        assert!(personal::managed_project(bob(), member, &base, &request.proof).is_err());
    }
    assert_eq!(fs::read_dir(&base).unwrap().count(), 0);
    let peers = owner.parties(&browser.gateway);
    let client = Client {
        authority: browser.operator.authority(),
        credential: &alice,
        target: owner.target,
        parties: &peers,
    };
    let value = personal::managed_project(client, &policy, &base, &request.proof).unwrap();
    assert_eq!(value["name"], "Monthly analysis");
    assert_eq!(value.as_object().unwrap().len(), 2);
    assert!(vis_codec::id::is_uuid(value["id"].as_str().unwrap()));
    request
        .accepted
        .send(serde_json::to_vec(&json!({"next":null,"value":value})).unwrap())
        .unwrap();
    assert_eq!(fs::read_dir(fixture.join("analytics")).unwrap().count(), 2);
    drop((store, admin));
    worker.join().unwrap();
    record.unwrap()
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
        authority: browser.operator.authority(),
        credential: &browser.current,
        target: browser.target,
        parties: &p,
    };
    let peers = owner.parties(&browser.gateway);
    let reader = Client {
        authority: browser.operator.authority(),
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
    for (start, accept) in [(7, false), (11, true)] {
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
        let Decision::Ticket(ticket, mut choices) =
            pair.invitation(&reader, Invite::Check).unwrap()
        else {
            panic!("missing invitation")
        };
        assert_eq!(choices.len(), 4);
        choices.sort_by(|a, b| a.1.cmp(&b.1));
        let id = |name: &str| {
            choices
                .iter()
                .find(|(_, title)| title == name)
                .unwrap()
                .0
                .as_str()
        };
        let chosen = id("Report review");
        let second = id("User activation analysis");
        let ids = vec![chosen.to_owned(), second.to_owned()];
        let other = id("Private plans");
        assert_ne!(chosen, other);
        assert!(
            pair.invitation(&reader, Invite::Decide(&stale, Some(&ids)))
                .is_err()
        );
        assert!(
            pair.invitation(&reader, Invite::Decide(&ticket, Some(&["unknown".into()])))
                .is_err()
        );
        if let Some(old) = previous.as_deref() {
            assert!(
                pair.invitation(&reader, Invite::Decide(old, Some(&ids)))
                    .is_err()
            );
        }
        assert!(
            pair.invitation(&author, Invite::Decide(&ticket, Some(&ids)))
                .is_err()
        );
        let sessions: Vec<_> = choices
            .iter()
            .map(|(id, name)| json!({"id":id,"name":name}))
            .collect();
        reply(
            json!({"ticket":ticket,"from":browser.label,"space":"Report","sessions":sessions}),
            start + 2,
        );
        let selected = accept.then_some(ids.as_slice());
        let reply = receive(json!({"ticket":ticket,"session":selected}));
        let decision = pair
            .invitation(&reader, Invite::Decide(&ticket, selected))
            .unwrap();
        assert!(matches!(
            (decision, accept),
            (Decision::Joined, true) | (Decision::Declined, false)
        ));
        assert!(
            pair.invitation(&reader, Invite::Decide(&ticket, Some(&ids)))
                .is_err()
        );
        if accept {
            reply(json!(pair.joined_space()), 15);
        } else {
            reply(json!(true), 12);
        }
        let reply = receive(json!({"status":true}));
        let status = pair.invitation(&author, Invite::Status).unwrap();
        assert!(matches!(
            (status, accept),
            (Decision::Joined, true) | (Decision::Declined, false)
        ));
        reply(
            json!(if accept { "joined" } else { "declined" }),
            if accept { 19 } else { start + 4 },
        );
        if accept {
            let space = pair.joined_space().to_owned();
            assert!(pair.invitation(&author, Invite::Manage(&space)).is_err());
            assert!(pair.invitation(&reader, Invite::Manage("unknown")).is_err());
            for (index, after) in [(16, Vec::new()), (18, ids.clone())] {
                let reply = receive(json!({"manageSpace":space}));
                let Decision::Editing { ticket: stale, .. } =
                    pair.invitation(&reader, Invite::Manage(&space)).unwrap()
                else {
                    panic!("missing edit")
                };
                let Decision::Editing {
                    ticket,
                    mut choices,
                    linked,
                } = pair.invitation(&reader, Invite::Manage(&space)).unwrap()
                else {
                    panic!("missing edit")
                };
                choices.sort_by(|a, b| a.1.cmp(&b.1));
                let options: Vec<_> = choices
                    .iter()
                    .map(|(id, name)| json!({"id":id,"name":name}))
                    .collect();
                assert_eq!(options, sessions);
                assert!(
                    pair.invitation(&reader, Invite::Replace(&stale, &after))
                        .is_err()
                );
                assert!(
                    pair.invitation(&author, Invite::Replace(&ticket, &after))
                        .is_err()
                );
                assert!(
                    pair.invitation(&reader, Invite::Replace(&ticket, &["unknown".into()]))
                        .is_err()
                );
                reply(
                    json!({"ticket":ticket,"sessions":options,"linked":linked}),
                    index,
                );
                let reply = receive(json!({"replace":ticket,"sessions":after}));
                assert!(matches!(
                    pair.invitation(&reader, Invite::Replace(&ticket, &after)),
                    Ok(Decision::Updated)
                ));
                assert!(
                    pair.invitation(&reader, Invite::Replace(&ticket, &after))
                        .is_err()
                );
                if after.is_empty() {
                    assert!(
                        pair.invitation(&reader, Invite::Visit(&space, chosen))
                            .is_err()
                    );
                    assert!(pair.invitation(&author, Invite::Status).is_err());
                }
                reply(json!(true), if index == 16 { 17 } else { 23 });
            }
            pair.assert_selected(chosen, second, other);
            pair.check_archived(&reader, second);
            pair.check_withdrawal(&reader, second);
            return other.to_owned();
        }
        previous = Some(ticket);
    }
    unreachable!()
}

fn check_denials(
    rt: &tokio::runtime::Handle,
    store: &crate::store::project_admin::ProjectStore,
    mut browser: Browser,
    mut project_files: ProjectFiles,
    post: &Receiver<Post>,
    tickets: &[String],
) -> (Browser, ProjectFiles) {
    for next in tickets {
        let request = post.recv_timeout(WAIT).unwrap();
        let next = next.clone();
        (browser, project_files) = rt
            .block_on(store.call(move |mut requests| {
                let parties = Parties {
                    gateway: &browser.gateway,
                    human: &browser.human,
                    client: &browser.client,
                };
                let client = Client {
                    authority: browser.operator.authority(),
                    credential: &browser.current,
                    target: browser.target,
                    parties: &parties,
                };
                project_files.dispatch(&mut requests, client, &request.proof, |value| {
                    assert_eq!(value, json!({"denied":true}));
                    request
                        .accepted
                        .send(serde_json::to_vec(&json!({"next":next,"value":value})).unwrap())
                        .unwrap();
                });
                Ok((browser, project_files))
            }))
            .unwrap();
    }
    (browser, project_files)
}
