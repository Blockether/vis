//! A third login has no Personal root. Only a separate host grant can
//! make the project visible. Keep the same tab open through withdrawal.
use super::*;
use crate::{
    client_proof::{
        authority::{Authority, Client},
        invitation::admission::restore_browser,
    },
    store::{
        backend::Backend,
        project_admin::{ProjectAdmin, Right, picker::browse::Browser},
    },
};
use std::{fs, os::unix::fs::DirBuilderExt};
use vis_store_sqlite::credentials::{Credentials, empty_seal};

pub(super) fn exercise(
    review: &Review,
    ledger: &Ledger,
    evidence: [String; 2],
    owner: &Registration,
    transport: &transport::Transport,
    input: &mut impl Write,
) {
    let (_, home) = crate::host::runtime::scratch::create("vis-guest-browser-").unwrap();
    let home = home.canonicalize().unwrap();
    for area in ["council", "personal", "analytics", "login"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(home.join(area))
            .unwrap();
    }
    fs::write(home.join("analytics/report.txt"), "42").unwrap();
    let mut db = Credentials::open(
        &home.join("login"),
        Slot(Arc::new(Mutex::new(empty_seal()))),
    )
    .unwrap();
    crate::client_proof::credentials::provision(&mut db, owner).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let mut live = host(&gateway);
    let genesis = process::verified(&evidence[0], Kind::Human);
    let person = genesis.human_id().unwrap();
    let human = History::restore(genesis, [], &live).unwrap();
    let client =
        History::restore(process::verified(&evidence[1], Kind::Client), [], &live).unwrap();
    live.member = Some(human.id());
    let parties = Parties {
        gateway: &gateway,
        human: &human,
        client: &client,
    };
    review
        .provision_browser(ledger, &mut db, &parties, &live)
        .unwrap();
    let target = restore_browser(ledger, &db, &parties, &mut live).unwrap();
    let (decision, _) = ledger
        .registration(*target.client.as_bytes())
        .unwrap()
        .unwrap();
    assert_eq!(decision.outcome, Outcome::Guest);
    let authority = Authority::new(db, live);
    let challenge = authority.issue(target, &parties, None).unwrap();
    let key = transport::ticket();
    let mut next = transport::ticket();
    writeln!(
        input,
        "{}",
        json!([
            std::str::from_utf8(challenge.document().unwrap()).unwrap(),
            key
        ])
    )
    .unwrap();
    let credential = transport.post(&key, |body| {
        let credential = authority.finish(challenge, target, &parties, body).unwrap();
        (credential, Some(json!({"guest":true,"next":next})))
    });
    let project = "11111111-2222-4333-8444-555555555555";
    let mut tab = Browser::new(
        &Client {
            authority: &authority,
            credential: &credential,
            target,
            parties: &parties,
        },
        project,
        "Analytics",
        "Alice",
    );
    let mut session = (authority, credential, gateway, human, client);
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let (store, mut admin, worker) = rt
        .block_on(ProjectAdmin::fixture(
            Backend::SqliteMemory,
            home.clone(),
            target.gateway,
        ))
        .unwrap();
    rt.block_on(admin.protect_personal(fs::File::open(home.join("personal")).unwrap()))
        .unwrap();
    rt.block_on(admin.bind_root(project, fs::File::open(home.join("analytics")).unwrap()))
        .unwrap();
    for step in 0..5 {
        if step == 1 {
            rt.block_on(admin.grant(person, project, vec![(Right::Read, u64::MAX)]))
                .unwrap();
        }
        if step == 3 {
            rt.block_on(admin.withdraw(person, project)).unwrap();
        }
        let ticket = std::mem::replace(&mut next, transport::ticket());
        let reply_key = next.clone();
        let handle = store.clone();
        (session, tab) = transport.post_async(&ticket, async move |body| {
            let (tx, rx) = tokio::sync::oneshot::channel();
            let state = handle
                .call(move |mut requests| {
                    let (authority, credential, gateway, human, client) = &session;
                    let parties = Parties {
                        gateway,
                        human,
                        client,
                    };
                    tab.dispatch(
                        &mut requests,
                        Client {
                            authority,
                            credential,
                            target,
                            parties: &parties,
                        },
                        &body,
                        |value| {
                            match step {
                                0 | 4 => assert_eq!(value, json!({"shared":null})),
                                1 => assert_eq!(value["shared"]["paths"], json!(["report.txt"])),
                                2 => assert_eq!(value["attachment"]["filename"], "report.txt"),
                                _ => assert_eq!(value, json!({"denied":true})),
                            }
                            tx.send(json!({"value":value,"next":reply_key})).unwrap();
                        },
                    );
                    Ok((session, tab))
                })
                .await
                .unwrap();
            (state, Some(rx.await.unwrap()))
        });
    }
    drop((session, store, admin));
    worker.join().unwrap();
    fs::remove_dir_all(home).unwrap();
}
