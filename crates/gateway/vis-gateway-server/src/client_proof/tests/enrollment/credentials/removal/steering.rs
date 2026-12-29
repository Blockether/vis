use super::*;
use crate::client_proof::session::steering::Admission;
use crate::client_proof::session::steering::Validity;
use crate::client_proof::session::steering::delivery::Host as Issuer;
use crate::client_proof::session::steering::scope_key;
use crate::client_proof::session::steering::{
    Current, Desk, Origin, Revocation, Right, Scope, Send, Stop,
};
use crate::identity_files::bootstrap::SteeringStorage;
use std::cell::Cell;
use vis_codec::id::SharedSpaceId;
use vis_store_sqlite::steering::Phase;
use vis_store_sqlite::steering::{Ledger, empty_seal};

use crate::client_proof::session::steering::invitations::{Decision, Offer};
fn propose(
    desk: &mut Desk<'_, Host>,
    owner: &Client<'_, Host>,
    person: IdentityId,
    origin: Origin,
    rights: &[Right],
) -> Offer {
    let version = desk.review(owner).unwrap().version;
    desk.invite(owner, version, person, origin, rights).unwrap()
}
pub(super) fn share(
    desk: &mut Desk<'_, Host>,
    owner: &Client<'_, Host>,
    user: &Client<'_, Host>,
    origin: Origin,
    rights: &[Right],
) {
    let offer = propose(desk, owner, user.target.human, origin, rights);
    desk.respond(user, &offer, Decision::Accept).unwrap();
}
fn revoke(
    desk: &mut Desk<'_, Host>,
    owner: &Client<'_, Host>,
    person: IdentityId,
    scope: Revocation<'_>,
) -> Result<(), Invalid> {
    let version = desk.review(owner)?.version;
    desk.revoke(owner, version, person, scope)
}

fn isolated(
    sessions: &Sessions<'_, Host>,
    leader: &Client<'_, Host>,
    visitor: &Client<'_, Host>,
    dir: &std::path::Path,
    base: &std::path::Path,
) {
    use crate::{host::runtime::member, identity_files::bootstrap::personal::Personal};
    use std::{fs, os::unix::fs::DirBuilderExt};
    use vis_store::{NavigationStore, NewProject};
    use vis_store_sqlite::ownership::session::PersonalPin;
    let private = |path: &std::path::Path| fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    private(base);
    member::reserve(base).unwrap();
    let files = Personal::enter_files(
        leader.authority,
        leader.credential,
        leader.target,
        leader.parties,
        base,
        &super::super::personal::LIVE,
    )
    .unwrap();
    let pin = files.main_pin(base);
    let store = sessions.store;
    let row = pin.row(store).unwrap();
    let root = pin.files().unwrap();
    let path = root.to_str().unwrap();
    let project = store
        .project_create(&NewProject {
            owner_id: Some(row.clone()),
            name: "Personal".into(),
            root: Some(path.into()),
            ..Default::default()
        })
        .unwrap();
    let gateway = leader.target.gateway;
    let peer = visitor.target.human;
    let pins = Pins(
        gateway,
        [
            (leader.target.human, row.clone()),
            (peer, sessions.members.owner(gateway, peer).unwrap()),
        ],
    );
    let local = Sessions {
        authority: sessions.authority,
        store,
        members: &pins,
    };
    let id = local
        .binding(leader.target)
        .unwrap()
        .create_personal(store, &project.id, path, || true)
        .unwrap();
    let personal = Some(PersonalPin {
        project: &project.id,
        root: path,
    });
    let key = scope_key(leader.target, &id, personal);
    let db = dir.canonicalize().unwrap().join("personal-ledger");
    private(&db);
    let anchor = dir.canonicalize().unwrap().join("host-trust");
    private(&anchor);
    let storage = || SteeringStorage::open(&db, &anchor, gateway, key);
    assert!(storage().is_err());
    SteeringStorage::provision(&db, &anchor, gateway, key).unwrap();
    assert!(SteeringStorage::provision(&db, &anchor, gateway, key).is_err());
    let host = Issuer::new(
        &|_| {
            Some(Current {
                epoch: std::num::NonZeroU64::MIN,
            })
        },
        base,
    );
    let open = || {
        Desk::open(
            &local,
            leader,
            &id,
            personal,
            &host,
            storage().map_err(|_| Invalid)?,
            std::num::NonZeroU64::MIN,
        )
    };
    assert!(open().is_err());
    member::bind(&root, &row).unwrap();
    let mut desk = open().unwrap();
    share(&mut desk, leader, visitor, Origin::Direct, &Right::SHARED);
    attachment(
        &mut desk,
        leader,
        visitor,
        &dir.join("bob-chat"),
        leader,
        store,
        &id,
    );
    desk.check(visitor, &id, &Origin::Direct, Right::Read)
        .unwrap();
    assert!(open().is_err());
    drop(desk);
    let file = db.join(vis_store_sqlite::steering::FILE);
    let prior = fs::read(&file).unwrap();
    let mut desk = open().unwrap();
    desk.check(visitor, &id, &Origin::Direct, Right::Read)
        .unwrap();
    revoke(&mut desk, leader, peer, Revocation::Session).unwrap();
    drop(desk);
    let latest = fs::read(&file).unwrap();
    fs::write(&file, prior).unwrap();
    assert!(open().is_err());
    assert!(SteeringStorage::provision(&db, &anchor, gateway, key).is_err());
    fs::write(&file, latest).unwrap();
    let mut desk = open().unwrap();
    assert!(
        desk.check(visitor, &id, &Origin::Direct, Right::Read)
            .is_err()
    );
    share(&mut desk, leader, visitor, Origin::Direct, &Right::SHARED);
    let moved = root.with_file_name("moved");
    fs::rename(&root, &moved).unwrap();
    private(&root);
    assert!(
        desk.check(visitor, &id, &Origin::Direct, Right::Read)
            .is_err()
    );
    fs::remove_dir(&root).unwrap();
    fs::rename(moved, &root).unwrap();
    desk.check(visitor, &id, &Origin::Direct, Right::Read)
        .unwrap();
    member::end(&row);
    assert!(
        desk.check(visitor, &id, &Origin::Direct, Right::Read)
            .is_err()
    );
    assert!(desk.retire_stale(|_| Validity::Removed).is_err());
}

fn attachment(
    desk: &mut Desk<'_, Host>,
    owner: &Client<'_, Host>,
    user: &Client<'_, Host>,
    home: &std::path::Path,
    member: &Client<'_, Host>,
    store: &vis_store_sqlite::SqliteStore,
    sid: &str,
) {
    use crate::client_proof::session::steering::attachment::WorkerScope;
    use vis_store::SessionStore;
    let row = store.session_scope(sid).unwrap().unwrap();
    let worker = WorkerScope {
        session: sid,
        runtime: &row.runtime_id,
        owner_row: row.owner_id.as_deref().unwrap_or("local"),
        root: row.root.as_deref().unwrap(),
        epoch: crate::host::project_work::generation(sid),
        assignment: store.steering_assignment(sid).unwrap(),
        current: &|| true,
        hand_over: &|send| send(),
    };
    let (mut chat, local) = crate::store::project_admin::note_share::tests::direct_chat(home);
    let admission = member
        .authority
        .registry(|registry| Ok(registry.admission))
        .unwrap();
    let room = chat.share_fixture(&local, member.target.human, admission);
    let origin = Origin::Space(room.clone());
    assert!(desk.attach(owner, &mut chat, &room).is_err());
    share(desk, owner, user, origin.clone(), &[Right::Send]);
    assert!(desk.attach(user, &mut chat, &room).is_err());
    assert!(desk.offer(&mut chat, user, &room, None).is_err());
    let attached = desk.attach(owner, &mut chat, &room).unwrap();
    for wrong in [
        WorkerScope {
            assignment: 0,
            ..worker
        },
        WorkerScope {
            hand_over: &|_| {},
            ..worker
        },
        WorkerScope {
            session: "wrong",
            ..worker
        },
        WorkerScope {
            owner_row: "wrong",
            ..worker
        },
        WorkerScope {
            root: "/wrong",
            ..worker
        },
        WorkerScope {
            runtime: "wrong",
            ..worker
        },
        WorkerScope {
            epoch: worker.epoch + 2,
            ..worker
        },
    ] {
        assert!(
            desk.project_origins(&mut chat, wrong, |_| panic!("wrong worker"))
                .is_err()
        );
    }
    let first = Cell::new(true);
    let replaced = WorkerScope {
        current: &|| first.replace(false),
        ..worker
    };
    assert!(
        desk.project_origins(&mut chat, replaced, |_| panic!("retired worker"))
            .is_err()
    );
    let projected = desk
        .project_origins(&mut chat, worker, |ids| ids.to_vec())
        .unwrap();
    assert_eq!(projected.as_slice(), std::slice::from_ref(&room));
    let origins = desk.origins(owner, &mut chat).unwrap();
    assert_eq!(origins.as_slice(), std::slice::from_ref(&room));
    assert!(desk.attachments(user).is_err());
    assert_eq!(attached.origin(desk, owner, &mut chat).unwrap(), &room);
    assert!(attached.origin(desk, user, &mut chat).is_err());
    let offer = attached.offer(desk, &mut chat, user, None).unwrap();
    let target = offer.target().clone();
    assert_eq!(target.space, room);
    let next = attached.offer(desk, &mut chat, user, None).unwrap();
    let view = next.view().unwrap();
    let ask = vis_contract::space_agent::SpaceAgentAsk {
        scope: view.scope,
        space: view.space,
        agent: view.agent,
        question: "queued".into(),
        message: None,
    };
    let body = vis_codec::json::to_vec(&ask).unwrap();
    let (queued, accepted) = next.receive(desk, &chat, user, &body).unwrap();
    assert!(accepted.accepted);
    assert_eq!(accepted.space, room.as_str());
    assert_eq!(
        desk.accept(user, queued.request()).unwrap(),
        Admission::Retry(Phase::Pending)
    );
    assert!(desk.detach(user, &attached).is_err());
    desk.detach(owner, &attached).unwrap();
    assert!(desk.start(user, queued.request()).is_err());
    desk.project_origins(&mut chat, worker, |ids| assert!(ids.is_empty()))
        .unwrap();
    assert!(attached.origin(desk, owner, &mut chat).is_err());
    assert!(desk.attach(owner, &mut chat, &room).is_err());
    share(desk, owner, user, origin.clone(), &[Right::Send]);
    assert!(desk.detach(owner, &attached).is_err());
    assert!(attached.offer(desk, &mut chat, user, None).is_err());
    assert!(offer.ask(desk, &chat, user, &target, "stale").is_err());
    let fresh = desk.attach(owner, &mut chat, &room).unwrap();
    fresh.offer(desk, &mut chat, user, None).unwrap();
    share(desk, owner, user, origin, &[Right::Send]);
    chat.unshare_fixture(&local, member.target.human, admission);
    assert!(fresh.origin(desk, owner, &mut chat).is_err());
    desk.project_origins(&mut chat, worker, |ids| assert!(ids.is_empty()))
        .unwrap();
    assert!(desk.origins(owner, &mut chat).unwrap().is_empty());
    let saved = desk.attachments(owner).unwrap().pop().unwrap();
    assert!(desk.detach(owner, &attached).is_err());
    desk.detach(owner, &saved).unwrap();
    assert!(desk.attachments(owner).unwrap().is_empty());
}

fn ordinary_owner(
    sessions: &Sessions<'_, Host>,
    owner: &Client<'_, Host>,
    member: &Client<'_, Host>,
    dir: &std::path::Path,
    base: &std::path::Path,
) {
    use vis_store::{NavigationStore, NewProject, NewSession, SessionStore};
    use vis_store_sqlite::ownership::session::MAIN_OWNER;
    let home = dir.canonicalize().unwrap().join("ordinary");
    let db = home.join("ledger");
    let root = home.join("project");
    use std::os::unix::fs::DirBuilderExt;
    std::fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(&db)
        .unwrap();
    std::fs::create_dir(&root).unwrap();
    let store = sessions.store;
    let project = store
        .project_create(&NewProject {
            name: "Personal".into(),
            root: Some(root.to_str().unwrap().into()),
            ..Default::default()
        })
        .unwrap();
    let sid = store
        .session_create(&NewSession {
            root: root.to_str().unwrap().into(),
            claimed: Some(true),
            ..Default::default()
        })
        .unwrap();
    store.session_set_project(&sid, Some(&project.id)).unwrap();
    let gateway = owner.target.gateway;
    let pins = Pins(
        gateway,
        [
            (owner.target.human, MAIN_OWNER.into()),
            (
                member.target.human,
                sessions
                    .members
                    .owner(gateway, member.target.human)
                    .unwrap(),
            ),
        ],
    );
    let main = Sessions {
        authority: sessions.authority,
        store,
        members: &pins,
    };
    let host = Issuer::new(
        &|_| {
            Some(Current {
                epoch: std::num::NonZeroU64::MIN,
            })
        },
        base,
    );
    let key = scope_key(owner.target, &sid, None);
    let slot = home.join("slot");
    std::fs::write(&slot, empty_seal(key)).unwrap();
    let open = || {
        Desk::open(
            &main,
            owner,
            &sid,
            None,
            &host,
            SteeringStorage::fixture(Ledger::open(&db, key, Slot(slot.clone())).unwrap()),
            std::num::NonZeroU64::MIN,
        )
    };
    let mut desk = open().unwrap();
    attachment(
        &mut desk,
        owner,
        member,
        &home.join("room"),
        member,
        store,
        &sid,
    );
    assert!(desk.review(member).is_err());
    let (mut chat, local) =
        crate::store::project_admin::note_share::tests::direct_chat(&home.join("rebind"));
    let admission = member
        .authority
        .registry(|registry| Ok(registry.admission))
        .unwrap();
    let room = chat.share_fixture(&local, member.target.human, admission);
    share(
        &mut desk,
        owner,
        member,
        Origin::Space(room.clone()),
        &[Right::Send],
    );
    let attached = desk.attach(owner, &mut chat, &room).unwrap();
    store
        .session_set_model_pref(&sid, Some("local"), Some("local"), None)
        .unwrap();
    assert!(attached.offer(&mut desk, &mut chat, member, None).is_ok());
    store.session_set_project(&sid, None).unwrap();
    assert!(desk.review(owner).is_err());
    assert!(open().is_err());
    store.session_set_project(&sid, Some(&project.id)).unwrap();
    assert!(attached.offer(&mut desk, &mut chat, member, None).is_err());
    drop(desk);
    assert!(
        attached
            .offer(&mut open().unwrap(), &mut chat, member, None)
            .is_err()
    );
}

pub(super) mod executor;
mod reading;
pub(super) async fn exercise<'a>(
    sessions: &'a Sessions<'a, Host>,
    [owner, user, phone]: [Client<'_, Host>; 3],
    [id, other]: [&str; 2],
    dir: &std::path::Path,
    policy: &'a Issuer<'a>,
    generation: &Cell<u64>,
) -> Desk<'a, Host> {
    isolated(sessions, &user, &owner, dir, policy.base);
    ordinary_owner(sessions, &owner, &user, dir, policy.base);
    let direct = Origin::Direct;
    let space =
        Origin::Space(SharedSpaceId::parse("space:0123456789abcdef0123456789abcdef").unwrap());
    let person = user.target.human;
    let key = scope_key(owner.target, id, None);
    let slot = dir.join("steering-slot");
    std::fs::write(&slot, empty_seal(key)).unwrap();
    let ledger = || Ledger::open(dir, key, Slot(slot.clone())).unwrap();
    let first = std::num::NonZeroU64::MIN;
    let executor = Cell::new(first);
    let storage = || SteeringStorage::fixture(ledger());
    let open = |epoch| Desk::open(sessions, &owner, id, None, policy, storage(), epoch);
    let reopen = || open(executor.get()).unwrap();
    let folder = dir.canonicalize().unwrap().join("private");
    assert!(!crate::host::runtime::member::owns(&folder));
    assert!(crate::host::runtime::member::outside_private(
        &[],
        Some(&std::fs::File::open(&folder).unwrap())
    ));
    let mut desk = reopen();
    attachment(
        &mut desk,
        &owner,
        &user,
        &dir.join("alice-chat"),
        &user,
        sessions.store,
        id,
    );
    assert!(Desk::open(sessions, &user, id, None, policy, storage(), first).is_err());
    assert!(Desk::open(sessions, &owner, other, None, policy, storage(), first).is_err());
    assert_ne!(
        key,
        scope_key(
            owner.target,
            id,
            Some(vis_store_sqlite::ownership::session::PersonalPin {
                project: "test",
                root: "/test"
            })
        )
    );

    let request = Send {
        session: id,
        origin: &direct,
        operation: [1; 32],
        text: "review",
        mention: None,
    };
    assert!(desk.accept(&user, request).is_err());
    let version = desk.review(&owner).unwrap().version;
    assert!(desk.review(&user).is_err());
    assert!(
        desk.invite(&user, version, person, direct.clone(), &[Right::Send])
            .is_err()
    );
    assert!(
        desk.invite(
            &owner,
            version,
            person,
            direct.clone(),
            &[Right::Send, Right::Send]
        )
        .is_err()
    );
    let offer = desk
        .invite(&owner, version, person, direct.clone(), &Right::SHARED)
        .unwrap();
    assert!(desk.check(&phone, id, &direct, Right::Read).is_err());
    assert!(desk.inbox(&owner).unwrap().is_empty());
    assert!(desk.respond(&owner, &offer, Decision::Accept).is_err());
    assert!(
        desk.revoke(&owner, version, person, Revocation::Session)
            .is_err()
    );
    assert!(
        desk.invite(&owner, version, person, direct.clone(), &[Right::Approve])
            .is_err()
    );
    let mut other_connection = reopen();
    let pending = other_connection.inbox(&phone).unwrap();
    assert_eq!(pending.len(), 1);
    assert!(pending[0] == offer);
    assert_eq!(offer.terms().rights, Right::SHARED);
    assert!(offer.expires_at_ms() > 0);
    let review = desk.review(&owner).unwrap();
    assert!(review.grants.is_empty());
    assert!(review.pending == pending);
    assert!(desk.cancel(&user, review.version, &offer).is_err());
    other_connection
        .respond(&phone, &offer, Decision::Decline)
        .unwrap();
    assert!(desk.respond(&user, &offer, Decision::Accept).is_err());
    let cancelled = propose(&mut desk, &owner, person, direct.clone(), &Right::SHARED);
    let version = desk.review(&owner).unwrap().version;
    desk.cancel(&owner, version, &cancelled).unwrap();
    assert!(
        other_connection
            .respond(&phone, &cancelled, Decision::Accept)
            .is_err()
    );
    let replaced = propose(&mut desk, &owner, person, direct.clone(), &[Right::Approve]);
    let latest = propose(&mut desk, &owner, person, direct.clone(), &[Right::Read]);
    assert!(desk.respond(&user, &replaced, Decision::Accept).is_err());
    let fail = dir.join("fail-advance");
    std::fs::write(&fail, []).unwrap();
    assert!(desk.respond(&user, &latest, Decision::Accept).is_err());
    std::fs::remove_file(fail).unwrap();
    assert!(desk.check(&user, id, &direct, Right::Read).is_err());
    other_connection
        .respond(&phone, &latest, Decision::Accept)
        .unwrap();
    assert!(desk.respond(&user, &latest, Decision::Accept).is_err());
    desk.check(&user, id, &direct, Right::Read).unwrap();
    let saved = dir.join("saved-root");
    std::fs::rename(&folder, &saved).unwrap();
    std::fs::create_dir(&folder).unwrap();
    assert!(desk.check(&user, id, &direct, Right::Read).is_err());
    assert!(reopen().check(&user, id, &direct, Right::Read).is_err());
    std::fs::remove_dir(&folder).unwrap();
    std::fs::rename(saved, &folder).unwrap();
    let change = propose(&mut desk, &owner, person, direct.clone(), &[Right::Approve]);
    desk.check(&user, id, &direct, Right::Read).unwrap();
    assert!(desk.check(&user, id, &direct, Right::Approve).is_err());
    revoke(&mut desk, &owner, person, Revocation::Origin(&direct)).unwrap();
    assert!(
        other_connection
            .respond(&phone, &change, Decision::Accept)
            .is_err()
    );
    let stale = propose(&mut desk, &owner, person, space.clone(), &[Right::Send]);
    generation.set(2);
    assert!(desk.inbox(&user).unwrap().is_empty());
    assert!(desk.respond(&user, &stale, Decision::Accept).is_err());
    generation.set(3);
    drop(other_connection);
    for right in [Right::Send, Right::Read, Right::Interrupt, Right::Approve] {
        share(&mut desk, &owner, &user, direct.clone(), &[right]);
        // History and each live event are gated by the same current Read.
        for item in ["history", "live"] {
            let delivered = desk.read_session(&user, id, || item);
            assert_eq!(delivered.ok(), (right == Right::Read).then_some(item));
        }
        for action in [Right::Send, Right::Read, Right::Interrupt, Right::Approve] {
            assert_eq!(
                desk.check(&user, id, &direct, action).is_ok(),
                action == right
            );
        }
    }
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    reading::exercise(&mut desk, &owner, &user, id, other, sessions.store);
    assert!(
        desk.accept(
            &user,
            Send {
                session: other,
                ..request
            }
        )
        .is_err()
    );
    let mention = Send {
        origin: &space,
        operation: [2; 32],
        ..request
    };
    assert!(desk.accept(&user, mention).is_err());
    // A pre-retention snapshot at both old limits must still accept new work.
    let mut existing = ledger();
    existing
        .update(
            || true,
            |state| {
                let revision = state
                    .grants
                    .iter()
                    .find(|g| g.space.is_none())
                    .unwrap()
                    .revision;
                for n in 1..=4096u64 {
                    let mut operation = [0; 32];
                    operation[24..].copy_from_slice(&n.to_be_bytes());

                    state.receipts.insert(
                        operation,
                        vis_store_sqlite::steering::Receipt {
                            person: *person.as_bytes(),
                            revision,
                            digest: [3; 32],
                            phase: Phase::Released,
                        },
                    );
                }
                Some(())
            },
        )
        .unwrap();
    drop(existing);
    let request = Send {
        operation: desk.operation(&user, &direct, [1; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, request).unwrap();
    let mut other_connection = reopen();
    revoke(&mut desk, &owner, person, Revocation::Origin(&direct)).unwrap();
    assert!(other_connection.start(&user, request).is_err());
    drop(other_connection);
    drop(desk);
    desk = reopen();
    assert!(desk.check(&phone, id, &direct, Right::Read).is_err());
    assert!(desk.start(&phone, request).is_err());
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    assert!(desk.start(&user, request).is_err());
    assert!(desk.accept(&user, request).is_err());
    let invalid_version = desk.review(&owner).unwrap().version;
    assert!(
        desk.invite(
            &owner,
            invalid_version,
            person,
            space.clone(),
            &Right::SHARED
        )
        .is_err()
    );
    share(&mut desk, &owner, &user, space.clone(), &[Right::Send]);
    let selected = Revocation::Origin(&space);
    assert!(desk.participation(&owner, Revocation::Session).is_err());
    let stale_view = desk.participation(&user, Revocation::Session).unwrap();
    assert_eq!(stale_view.rights().count(), 2);
    let offered = propose(&mut desk, &owner, person, space.clone(), &[Right::Send]);
    assert!(desk.leave(&phone, &stale_view).is_err());
    let view = desk.participation(&user, selected).unwrap();
    assert_eq!(view.rights().count(), 1);
    assert_eq!(view.rights().next().unwrap().1, &[Right::Send]);
    assert_eq!(view.pending_count(), 1);
    assert!(desk.leave(&owner, &view).is_err());
    let explicit = |desk: &mut Desk<'_, Host>, send: Send<'_>| {
        use crate::client_proof::session::steering::mention::{Address, Lease, Member, Window};
        let Origin::Space(space) = send.origin else {
            panic!("expected a Space")
        };
        desk.address(
            &user,
            Window {
                gateway: owner.target.gateway,
                space,
                lease: Lease::new().unwrap(),
                epoch: std::num::NonZeroU64::new(generation.get()).unwrap(),
                sender: Member {
                    human: person,
                    stamp: [1; 32],
                },
                owner: Member {
                    human: owner.target.human,
                    stamp: [2; 32],
                },
                audience: &[[1; 32], [2; 32]],
            },
            Address::Session {
                session: send.session,
                operation: send.operation,
                question: send.text,
                selected: None,
            },
        )
        .unwrap()
        .unwrap()
    };
    let wait = Send {
        operation: desk.operation(&user, &space, [88; 16]).unwrap(),
        ..mention
    };
    let wait = explicit(&mut desk, wait);
    let wait = wait.request();
    desk.accept(&phone, wait).unwrap();
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    let mut peer = reopen();
    peer.leave(&phone, &view).unwrap();
    assert!(desk.leave(&user, &view).is_err());
    assert!(desk.respond(&user, &offered, Decision::Accept).is_err());
    desk.check(&user, id, &direct, Right::Read).unwrap();
    assert!(desk.check(&user, id, &space, Right::Send).is_err());
    share(&mut desk, &owner, &user, space.clone(), &[Right::Send]);
    assert!(desk.leave(&user, &view).is_err());
    assert!(peer.start(&user, wait).is_err());
    let all = peer.participation(&phone, Revocation::Session).unwrap();
    desk.leave(&user, &all).unwrap();
    assert_eq!(
        peer.participation(&phone, Revocation::Session)
            .unwrap()
            .rights()
            .count(),
        0
    );
    drop(peer);
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    share(&mut desk, &owner, &user, space.clone(), &[Right::Send]);
    let mention = Send {
        operation: desk.operation(&user, &space, [2; 16]).unwrap(),
        ..mention
    };
    let mention = explicit(&mut desk, mention);
    let mention = mention.request();
    assert_eq!(desk.accept(&user, mention).unwrap(), Admission::New);
    assert_eq!(
        desk.accept(&phone, mention).unwrap(),
        Admission::Retry(Phase::Pending)
    );
    assert!(
        desk.accept(
            &phone,
            Send {
                text: "different",
                ..mention
            }
        )
        .is_err()
    );
    assert!(
        desk.start(
            &phone,
            Send {
                origin: &direct,
                ..mention
            }
        )
        .is_err()
    );
    drop(desk);
    desk = reopen();
    assert!(desk.release(&user, mention, "result").is_err());
    let first_run = desk.start(&phone, mention).unwrap();
    drop(desk);
    desk = reopen();
    assert_eq!(
        desk.accept(&user, mention).unwrap(),
        Admission::Retry(Phase::Started)
    );
    assert!(desk.start(&user, mention).is_err());
    assert!(desk.release(&owner, mention, "result").is_err());
    assert!(
        desk.release(
            &user,
            Send {
                operation: [6; 32],
                ..mention
            },
            "result"
        )
        .is_err()
    );
    assert!(
        desk.release(
            &user,
            Send {
                text: "other",
                ..mention
            },
            "result"
        )
        .is_err()
    );
    // Independent ledgers can issue the same ID. A started request from
    // one session must not release the matching operation in another.
    {
        use std::os::unix::fs::DirBuilderExt;
        let second_id = sessions
            .create(
                owner.credential,
                owner.target,
                owner.parties,
                &NewSession {
                    root: dir
                        .canonicalize()
                        .unwrap()
                        .join("private")
                        .to_str()
                        .unwrap()
                        .into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let second_dir = dir.join("second-ledger");
        std::fs::DirBuilder::new()
            .mode(0o700)
            .create(&second_dir)
            .unwrap();
        let scope = scope_key(owner.target, &second_id, None);
        let slot = second_dir.join("slot");
        std::fs::write(&slot, empty_seal(scope)).unwrap();
        // Match even the grant revision so only the session scope differs.
        let revision = ledger()
            .update(
                || true,
                |state| {
                    state
                        .receipts
                        .get(&mention.operation)
                        .map(|row| row.revision)
                },
            )
            .unwrap();
        let mut ledger = Ledger::open(&second_dir, scope, Slot(slot.clone())).unwrap();
        ledger
            .update(
                || true,
                |s| {
                    s.revision = revision.checked_sub(3)?; // project entry, invite, acceptance
                    Some(())
                },
            )
            .unwrap();
        let second_policy = |_: Scope<'_>| {
            Some(Current {
                epoch: std::num::NonZeroU64::new(generation.get()).unwrap(),
            })
        };
        let second_policy = Issuer::new(&second_policy, policy.base);
        let mut second = Desk::open(
            sessions,
            &owner,
            &second_id,
            None,
            &second_policy,
            SteeringStorage::fixture(ledger),
            first,
        )
        .unwrap();
        let elsewhere = desk.participation(&user, Revocation::Session).unwrap();
        assert!(second.leave(&user, &elsewhere).is_err());
        let foreign = propose(&mut desk, &owner, person, direct.clone(), &[Right::Read]);
        assert!(second.respond(&user, &foreign, Decision::Accept).is_err());
        let snapshot = desk.review(&owner).unwrap();
        assert!(
            second
                .revoke(&owner, snapshot.version, person, Revocation::Session)
                .is_err()
        );
        desk.cancel(&owner, snapshot.version, &foreign).unwrap();
        let origin = space.clone();
        share(&mut second, &owner, &user, origin.clone(), &[Right::Send]);
        let copy = Send {
            session: &second_id,
            origin: &origin,
            ..mention
        };
        assert_eq!(
            second.operation(&user, &origin, [2; 16]).unwrap(),
            copy.operation
        );
        let copy = explicit(&mut second, copy);
        let copy = copy.request();
        second.accept(&user, copy).unwrap();
        let stored = Ledger::open(&second_dir, scope, Slot(slot))
            .unwrap()
            .update(|| true, |s| Some(s.receipts.get(&copy.operation)?.revision))
            .unwrap();
        assert_eq!(stored, revision);
        second.start(&user, copy).unwrap();
        assert!(second.stopped(&first_run, Stop::Failed).is_err());
        assert!(second.release(&user, mention, "result").is_err());
        assert!(desk.release(&user, copy, "other result").is_err());
        assert_eq!(
            second.release(&user, copy, "other result").unwrap(),
            (origin, "other result")
        );
    }

    assert_eq!(
        desk.release(&user, mention, "result").unwrap(),
        (space.clone(), "result")
    );
    drop(desk);
    desk = reopen();
    assert_eq!(
        desk.accept(&phone, mention).unwrap(),
        Admission::Retry(Phase::Released)
    );
    assert!(desk.start(&phone, mention).is_err());
    assert!(desk.release(&phone, mention, "result").is_err());
    let cancelled = Send {
        operation: desk.operation(&user, &direct, [4; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, cancelled).unwrap();
    desk.withdraw(&phone, cancelled).unwrap();
    assert!(desk.start(&user, cancelled).is_err());
    let wrong =
        Origin::Space(SharedSpaceId::parse("space:1123456789abcdef0123456789abcdef").unwrap());
    assert!(
        desk.accept(
            &user,
            Send {
                origin: &wrong,
                ..mention
            }
        )
        .is_err()
    );
    let last = Send {
        operation: desk.operation(&user, &direct, [3; 16]).unwrap(),
        ..request
    };
    let done = Send {
        operation: desk.operation(&user, &direct, [5; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, done).unwrap();
    desk.start(&phone, done).unwrap();
    assert!(desk.withdraw(&user, done).is_err());
    assert_eq!(
        desk.release(&user, done, "private").unwrap(),
        (direct.clone(), "private")
    );
    // A restart is not a reconnect. Only direct pending work may survive.
    let orphan = Send {
        operation: desk.operation(&user, &space, [31; 16]).unwrap(),
        ..mention
    };
    let orphan = explicit(&mut desk, orphan);
    let orphan = orphan.request();
    let waiting = Send {
        operation: desk.operation(&user, &space, [32; 16]).unwrap(),
        ..mention
    };
    let waiting = explicit(&mut desk, waiting);
    let waiting = waiting.request();
    let unused = Send {
        operation: desk.operation(&user, &space, [33; 16]).unwrap(),
        ..mention
    };
    let unused = explicit(&mut desk, unused);
    let unused = unused.request();
    let queued = Send {
        operation: desk.operation(&user, &direct, [34; 16]).unwrap(),
        ..request
    };
    assert!(desk.status(&phone, &space, orphan.operation).is_err());
    assert_eq!(desk.accept(&user, orphan).unwrap(), Admission::New);
    assert_eq!(
        desk.status(&phone, &space, orphan.operation).unwrap(),
        Phase::Pending
    );
    assert!(desk.status(&phone, &direct, orphan.operation).is_err());
    let orphan_run = desk.start(&user, orphan).unwrap();
    desk.accept(&user, waiting).unwrap();
    desk.accept(&user, queued).unwrap();
    let restart_offer = propose(&mut desk, &owner, person, direct.clone(), &[Right::Approve]);
    let before_restart = desk
        .participation(&user, Revocation::Origin(&space))
        .unwrap();
    let mut stale = desk;
    executor.set(std::num::NonZeroU64::new(2).unwrap());
    let mut desk = reopen();
    assert!(open(first).is_err());
    assert!(desk.leave(&phone, &before_restart).is_err());
    assert!(
        desk.respond(&phone, &restart_offer, Decision::Accept)
            .is_err()
    );
    assert!(stale.check(&user, id, &direct, Right::Read).is_err());
    assert_eq!(
        desk.accept(&phone, orphan).unwrap(),
        Admission::Retry(Phase::OutcomeUnknown)
    );
    assert_eq!(
        desk.status(&phone, &space, orphan.operation).unwrap(),
        Phase::OutcomeUnknown
    );
    assert_eq!(
        desk.status(&phone, &space, waiting.operation).unwrap(),
        Phase::Withdrawn
    );
    assert!(desk.accept(&phone, waiting).is_err());
    drop(desk);
    let mut desk = reopen();
    assert!(stale.stopped(&orphan_run, Stop::Failed).is_err());
    assert!(desk.stopped(&orphan_run, Stop::Canceled).is_err());
    assert!(stale.release(&user, orphan, "result").is_err());
    assert!(desk.start(&phone, waiting).is_err());
    assert!(desk.accept(&phone, unused).is_err());
    assert!(desk.release(&user, orphan, "result").is_err());
    assert!(desk.start(&user, orphan).is_err());
    desk.withdraw(&phone, queued).unwrap();
    // Removing access to the session must cover every path to it.
    share(&mut desk, &owner, &user, wrong.clone(), &[Right::Send]);
    let in_space = Send {
        operation: desk.operation(&user, &space, [41; 16]).unwrap(),
        ..mention
    };
    let in_space = explicit(&mut desk, in_space);
    let in_space = in_space.request();
    let other_space = Send {
        operation: desk.operation(&user, &wrong, [42; 16]).unwrap(),
        origin: &wrong,
        ..mention
    };
    let other_space = explicit(&mut desk, other_space);
    let other_space = other_space.request();
    let in_session = Send {
        operation: desk.operation(&user, &direct, [43; 16]).unwrap(),
        ..request
    };
    for send in [in_space, other_space, in_session] {
        desk.accept(&user, send).unwrap();
    }
    assert!(desk.start(&phone, other_space).is_err());
    let revoked_run = desk.start(&phone, in_space).unwrap();
    assert!(desk.start(&user, other_space).is_err());
    let pending_offer = propose(&mut desk, &owner, person, direct.clone(), &[Right::Approve]);
    let mut connected = reopen();
    assert!(revoke(&mut desk, &user, person, Revocation::Session).is_err());
    let fail = dir.join("fail-advance");
    std::fs::write(&fail, []).unwrap();
    assert!(revoke(&mut desk, &owner, person, Revocation::Session).is_err());
    std::fs::remove_file(fail).unwrap();
    for send in [in_space, other_space, in_session] {
        assert!(
            connected
                .status(&phone, send.origin, send.operation)
                .is_ok()
        );
    }
    revoke(&mut desk, &owner, person, Revocation::Session).unwrap();
    revoke(&mut desk, &owner, person, Revocation::Session).unwrap();
    for send in [in_space, other_space, in_session] {
        assert!(
            connected
                .status(&phone, send.origin, send.operation)
                .is_err()
        );
    }
    assert!(
        connected
            .respond(&phone, &pending_offer, Decision::Accept)
            .is_err()
    );
    assert!(connected.release(&phone, in_space, "result").is_err());
    drop(connected);
    drop(desk);
    desk = reopen();
    for origin in [&space, &wrong, &direct] {
        assert!(desk.check(&user, id, origin, Right::Send).is_err());
    }
    for origin in [&space, &wrong] {
        share(&mut desk, &owner, &user, origin.clone(), &[Right::Send]);
    }
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    for send in [in_space, other_space, in_session] {
        assert!(desk.status(&user, send.origin, send.operation).is_err());
    }
    assert!(desk.release(&user, in_space, "result").is_err());
    for send in [other_space, in_session] {
        assert!(desk.start(&phone, send).is_err());
    }
    // A revoked start holds the slot until a trusted stop, even after regrant.
    let failed = Send {
        operation: desk.operation(&user, &direct, [51; 16]).unwrap(),
        ..request
    };
    let withheld = Send {
        operation: desk.operation(&user, &space, [52; 16]).unwrap(),
        ..mention
    };
    let withheld = explicit(&mut desk, withheld);
    let withheld = withheld.request();
    let stopped = Send {
        operation: desk.operation(&user, &direct, [53; 16]).unwrap(),
        ..request
    };
    for input in [failed, withheld, stopped] {
        desk.accept(&user, input).unwrap();
    }
    assert!(desk.start(&phone, failed).is_err());
    desk.stopped(&revoked_run, Stop::Unpublished).unwrap();
    assert!(desk.stopped(&revoked_run, Stop::Canceled).is_err());
    let run = desk.start(&phone, failed).unwrap();
    desk.stopped(&run, Stop::Failed).unwrap();
    assert!(desk.stopped(&run, Stop::Canceled).is_err());
    let complete = desk.start(&user, withheld).unwrap();
    desk.stopped(&complete, Stop::Unpublished).unwrap();
    let running = desk.start(&user, stopped).unwrap();
    desk.stopped(&running, Stop::Canceled).unwrap();
    drop(desk);
    desk = reopen();
    for (input, phase) in [
        (failed, Phase::Failed),
        (withheld, Phase::PublicationDenied),
        (stopped, Phase::Canceled),
    ] {
        assert_eq!(
            desk.status(&phone, input.origin, input.operation).unwrap(),
            phase
        );
        assert_eq!(desk.accept(&phone, input).unwrap(), Admission::Retry(phase));
        assert!(desk.start(&user, input).is_err());
        assert!(desk.release(&user, input, "result").is_err());
    }
    // A single sender cannot consume the whole session's pending budget.
    let ids: Vec<_> = (10..=27)
        .map(|n| desk.operation(&user, &direct, [n; 16]).unwrap())
        .collect();
    let pending = |n: usize| Send {
        operation: ids[n - 10],
        ..request
    };
    for n in 10..26 {
        desk.accept(&user, pending(n)).unwrap();
    }
    drop(desk);
    desk = reopen();
    assert!(desk.accept(&phone, pending(26)).is_err());
    desk.accept(&phone, pending(10)).unwrap();
    desk.withdraw(&phone, pending(10)).unwrap();
    desk.accept(&user, pending(26)).unwrap();
    desk.withdraw(&phone, pending(11)).unwrap();
    assert!(desk.accept(&user, last).is_err());
    let last = Send {
        operation: desk.operation(&user, &direct, [35; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, last).unwrap();
    revoke(&mut desk, &owner, person, Revocation::Origin(&direct)).unwrap();
    desk.check(&phone, id, &space, Right::Send).unwrap();
    drop(desk);
    desk = reopen();
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    assert!(desk.accept(&user, last).is_err());
    let last = pending(27);
    assert_eq!(desk.accept(&user, last).unwrap(), Admission::New);
    generation.set(4);
    assert!(desk.start(&user, last).is_err());
    share(&mut desk, &owner, &user, space.clone(), &[Right::Send]);
    let next = Send {
        operation: desk.operation(&user, &space, [54; 16]).unwrap(),
        ..mention
    };
    let next = explicit(&mut desk, next);
    let next = next.request();
    desk.accept(&phone, next).unwrap();
    desk.retire_stale(|_| Validity::Unknown).unwrap();
    assert!(desk.start(&phone, next).is_err());
    desk.retire_stale(|_| Validity::Current(std::num::NonZeroU64::new(generation.get()).unwrap()))
        .unwrap();
    let run = desk.start(&phone, next).unwrap();
    let removed = Send {
        operation: desk.operation(&user, &space, [55; 16]).unwrap(),
        ..mention
    };
    let removed = explicit(&mut desk, removed);
    let removed = removed.request();
    desk.accept(&phone, removed).unwrap();
    desk.retire_stale(|_| Validity::Removed).unwrap();
    assert_eq!(
        desk.status(&phone, &space, removed.operation).unwrap(),
        Phase::Withdrawn
    );
    desk.stopped(&run, Stop::Unpublished).unwrap();
    // A project close/reopen invalidates both origins even with the same
    // session ID, sender, policy epoch and executor.
    share(&mut desk, &owner, &user, direct.clone(), &Right::SHARED);
    let stale_offer = propose(&mut desk, &owner, person, direct.clone(), &[Right::Read]);
    let queued = Send {
        operation: desk.operation(&user, &direct, [56; 16]).unwrap(),
        ..request
    };
    let unused = Send {
        operation: desk.operation(&user, &direct, [57; 16]).unwrap(),
        ..request
    };
    let active = Send {
        operation: desk.operation(&phone, &space, [58; 16]).unwrap(),
        ..mention
    };
    let active = explicit(&mut desk, active);
    let active = active.request();
    desk.accept(&phone, active).unwrap();
    let active_run = desk.start(&user, active).unwrap();
    desk.accept(&user, queued).unwrap();
    let mut same = reopen();
    assert_eq!(
        same.status(&phone, &direct, queued.operation).unwrap(),
        Phase::Pending
    );
    let fence = crate::host::project_work::Fence::close(vec![id.into()]).unwrap();
    assert!(desk.check(&user, id, &direct, Right::Read).is_err());
    assert!(open(executor.get()).is_err());
    drop(fence);
    assert!(same.release(&user, active, "result").is_err());
    let mut fresh = reopen();
    assert!(
        fresh
            .respond(&phone, &stale_offer, Decision::Accept)
            .is_err()
    );
    assert!(fresh.check(&phone, id, &direct, Right::Read).is_err());
    assert!(fresh.check(&user, id, &space, Right::Send).is_err());
    share(&mut fresh, &owner, &user, direct.clone(), &Right::SHARED);
    assert!(desk.check(&user, id, &direct, Right::Read).is_err());
    assert!(fresh.accept(&user, unused).is_err());
    assert!(fresh.start(&phone, queued).is_err());
    let new = Send {
        operation: fresh.operation(&phone, &direct, [59; 16]).unwrap(),
        ..request
    };
    fresh.accept(&user, new).unwrap();
    assert!(desk.retire_stale(|_| Validity::Removed).is_err());
    assert_eq!(
        fresh.status(&phone, &direct, new.operation).unwrap(),
        Phase::Pending
    );
    assert!(fresh.start(&phone, new).is_err());
    fresh.stopped(&active_run, Stop::Unpublished).unwrap();
    fresh.start(&phone, new).unwrap();
    fresh.release(&user, new, "ok").unwrap();
    let pending = propose(&mut fresh, &owner, person, direct.clone(), &[Right::Read]);
    let before = fresh.participation(&user, Revocation::Session).unwrap();
    let cleanup = |row: Option<String>| {
        let gateway = owner.target.gateway;
        let leader = owner.target.human;
        let pins = Pins(
            gateway,
            [
                (leader, sessions.members.owner(gateway, leader).unwrap()),
                (
                    if row.is_some() { person } else { leader },
                    row.unwrap_or_default(),
                ),
            ],
        );
        let unavailable = Sessions {
            authority: sessions.authority,
            store: sessions.store,
            members: &pins,
        };
        let mut maintenance = Desk::open(
            &unavailable,
            &owner,
            id,
            None,
            policy,
            storage(),
            executor.get(),
        )
        .unwrap();
        assert!(
            maintenance
                .participation(&user, Revocation::Session)
                .is_err()
        );
        maintenance
            .retire_stale(|_| {
                Validity::Current(std::num::NonZeroU64::new(generation.get()).unwrap())
            })
            .unwrap();
    };
    let phase = |id| {
        ledger()
            .update(|| true, |state| Some(state.receipts.get(&id)?.phase))
            .unwrap()
    };
    let unbound = Send {
        operation: fresh.operation(&user, &direct, [61; 16]).unwrap(),
        ..new
    };
    fresh.accept(&user, unbound).unwrap();
    cleanup(None);
    assert_eq!(phase(unbound.operation), Phase::Pending);
    cleanup(Some("01234567-89ab-4cde-8123-456789abcdef".into()));
    assert_eq!(phase(unbound.operation), Phase::Withdrawn);
    let queued = Send {
        operation: fresh.operation(&user, &direct, [60; 16]).unwrap(),
        ..new
    };
    fresh.accept(&user, queued).unwrap();
    user.authority
        .test_registry(|host| host.admission = [2; 32]);
    assert!(fresh.check(&user, id, &direct, Right::Read).is_err());
    assert!(fresh.inbox(&user).unwrap().is_empty());
    assert!(fresh.respond(&user, &pending, Decision::Accept).is_err());
    assert!(
        fresh
            .participation(&user, Revocation::Session)
            .unwrap()
            .rights()
            .next()
            .is_none()
    );
    assert!(fresh.leave(&user, &before).is_err());
    assert!(fresh.start(&phone, queued).is_err());
    assert!(fresh.status(&user, &direct, queued.operation).is_err());
    // A returning member may not have a new usable store row yet.
    cleanup(None);
    assert_eq!(phase(queued.operation), Phase::Withdrawn);
    let parent = sessions
        .create(
            owner.credential,
            owner.target,
            owner.parties,
            &NewSession {
                root: dir.canonicalize().unwrap().to_str().unwrap().into(),
                ..Default::default()
            },
        )
        .unwrap();
    let nested = dir.join("overlap-ledger");
    std::os::unix::fs::DirBuilderExt::mode(&mut std::fs::DirBuilder::new(), 0o700)
        .create(&nested)
        .unwrap();
    let scope = scope_key(owner.target, &parent, None);
    let seal = nested.join("slot");
    std::fs::write(&seal, empty_seal(scope)).unwrap();
    assert!(
        Desk::open(
            sessions,
            &owner,
            &parent,
            None,
            policy,
            SteeringStorage::fixture(Ledger::open(&nested, scope, Slot(seal)).unwrap()),
            first
        )
        .is_err()
    );
    share(&mut fresh, &owner, &user, direct.clone(), &Right::SHARED);
    assert!(fresh.start(&phone, queued).is_err());
    let row = sessions.members.owner(user.target.gateway, person).unwrap();
    Box::pin(executor::exercise(
        &mut fresh,
        |rotate| {
            if rotate {
                executor.set(executor.get().checked_add(1).unwrap());
            }
            reopen()
        },
        [&owner, &user, &phone],
        Send {
            origin: &space,
            ..new
        },
        (policy, generation, sessions.store),
        &row,
        &dir.join("fail-advance"),
    ))
    .await;
    fresh
}
