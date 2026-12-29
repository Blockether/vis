use super::super::steering::executor::{authorization, packet};
use super::*;
use crate::client_proof::portal::steering::{Path as Action, Reply};
use crate::client_proof::session::steering::{
    bootstrap::registry::{self, Entry, Policy},
    executor::Model,
    operator::{Assignment as Profile, Sender},
};
use crate::identity_files::bootstrap::AssignmentRoots;
use vis_contract::space_agent::{
    SpaceAgentAccess, SpaceAgentAsk, SpaceAgentCatalog, SpaceAgentChange, SpaceAgentDiscovery,
    SpaceAgentListing, SpaceAgentPermissionKind as Kind, SpaceAgentRoom,
};

fn request(client: &Client<'_, Host>, path: &str, body: Vec<u8>) -> hyper::Request<Vec<u8>> {
    let mut req = packet(Action::Offer, &authorization(client), body);
    *req.uri_mut() = format!("{}{path}", registry::PREFIX).parse().unwrap();
    req
}
#[track_caller]
fn decode<T: serde::de::DeserializeOwned>(reply: Reply) -> T {
    assert_eq!(reply.response.status(), 200);
    serde_json::from_slice(reply.response.body()).unwrap()
}
fn change(ticket: String) -> Vec<u8> {
    vis_codec::json::to_vec(&SpaceAgentChange { ticket }).unwrap()
}

pub(super) fn exercise(
    sessions: &Sessions<'_, Host>,
    owner: &Client<'_, Host>,
    other: &Client<'_, Host>,
    id: &str,
    home: &Path,
    base: &Path,
    model: Model<'_>,
) {
    let (mut chat, local) =
        crate::store::project_admin::note_share::tests::direct_chat(&home.join("registry-chat"));
    let admission = other
        .authority
        .registry(|registry| Ok(registry.admission))
        .unwrap();
    let room = chat.share_fixture(&local, other.target.human, admission);
    let profile = Profile {
        session: id.into(),
        alias: "Planner".into(),
        provider: model.provider_id.into(),
        model: model.name.into(),
        send: vec![Sender {
            space: room.clone(),
            human: *other.target.human.as_bytes(),
        }],
    };
    let policy = Policy::new(&profile, owner.target.human);
    let current = |scope: crate::client_proof::session::steering::Scope<'_>| policy.current(scope);
    let host = delivery::Host::new(&current, base);
    let db = home.join("private-ledgers");
    let anchor = home.join("private-heads");
    for path in [&db, &anchor] {
        std::fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let roots = AssignmentRoots::pin(&db, &anchor).unwrap();
    let mut service = Service::default();
    const ORIGIN: &str = "https://test.invalid";
    assert!(
        service
            .reopen(sessions, owner, &host, &roots, &profile, ORIGIN)
            .is_err()
    );
    roots
        .provision(owner.target.gateway, scope_key(owner.target, id, None))
        .unwrap();
    service
        .reopen(sessions, owner, &host, &roots, &profile, ORIGIN)
        .unwrap();
    let mut entries = [Entry::new(service.running().unwrap(), &policy, model).unwrap()];
    let body = || {
        vis_codec::json::to_vec(&SpaceAgentRoom {
            space: room.as_str().into(),
        })
        .unwrap()
    };
    assert!(
        registry::dispatch(&mut [], owner, &mut chat, request(owner, "catalog", body())).is_none()
    );
    let mut wrong = request(owner, "catalog", body());
    wrong.headers_mut().remove(hyper::header::ORIGIN);
    assert_eq!(
        registry::dispatch(&mut entries, owner, &mut chat, wrong)
            .unwrap()
            .response
            .status(),
        403
    );
    let call = |entries: &mut [Entry<'_, '_, Host>],
                chat: &mut crate::store::project_admin::note_share::desk::Desk,
                client: &Client<'_, Host>,
                path: &str,
                bytes| {
        registry::dispatch(entries, client, chat, request(client, path, bytes)).unwrap()
    };
    macro_rules! post {
        ($who:expr,$path:expr,$bytes:expr) => {
            call(&mut entries, &mut chat, $who, $path, $bytes)
        };
    }
    let first: SpaceAgentCatalog = decode(post!(owner, "catalog", body()));
    let own = &first.own.first().unwrap().handle;
    assert_eq!(first.own.first().unwrap().session, id);
    let empty: SpaceAgentCatalog = decode(post!(other, "catalog", body()));
    assert!(empty.own.is_empty() && empty.peers.is_empty());
    let listing = format!("{own}/list");
    assert_eq!(
        post!(other, &listing, b"{}".to_vec()).response.status(),
        403
    );
    let permission = |reply, kind| {
        let mut rows = decode::<SpaceAgentAccess>(reply).rows;
        assert_eq!(rows.len(), 1);
        let row = rows.pop().unwrap();
        assert_eq!(row.kind, kind);
        change(row.ticket)
    };
    let stale = permission(post!(owner, "access", body()), Kind::Propose);
    use vis_store::{NavigationStore, SpacePatch};
    let navigation = vis_store_sqlite::SqliteStore::open(home.join("registry-chat/main")).unwrap();
    for archived in [true, false] {
        navigation
            .space_update(
                &local,
                &SpacePatch {
                    archived: Some(archived),
                    ..Default::default()
                },
            )
            .unwrap()
            .unwrap();
    }
    assert_eq!(post!(owner, "invite", stale).response.status(), 403);
    let first: SpaceAgentCatalog = decode(post!(owner, "catalog", body()));
    let own = &first.own.first().unwrap().handle;
    let listing = format!("{own}/list");
    let invite = permission(post!(owner, "access", body()), Kind::Propose);
    assert_eq!(
        post!(other, "invite", invite.clone()).response.status(),
        403
    );
    assert_eq!(
        post!(owner, "invite", invite.clone()).response.status(),
        200
    );
    assert_eq!(post!(owner, "invite", invite).response.status(), 403);
    let consent = permission(post!(other, "access", body()), Kind::Invited);
    assert_eq!(
        post!(other, "accept", consent.clone()).response.status(),
        200
    );
    assert_eq!(post!(other, "accept", consent).response.status(), 403);
    assert_eq!(
        decode::<SpaceAgentCatalog>(post!(other, "catalog", body())),
        empty
    );
    let list: SpaceAgentListing = decode(post!(owner, &listing, b"{}".to_vec()));
    assert!(!list.attached);
    assert_eq!(
        post!(owner, &format!("{own}/attach"), change(list.ticket))
            .response
            .status(),
        200
    );
    let catalog: SpaceAgentCatalog = decode(post!(other, "catalog", body()));
    assert!(catalog.own.is_empty());
    let peer = catalog.peers.first().unwrap();
    assert_ne!(peer, own);
    let path = format!("{peer}/discover");
    assert_eq!(post!(owner, &path, b"{}".to_vec()).response.status(), 403);
    let view = decode::<SpaceAgentDiscovery>(post!(other, &path, b"{}".to_vec())).offer;
    assert_eq!(
        decode::<SpaceAgentCatalog>(post!(other, "catalog", body())),
        catalog
    );
    let question = vis_codec::json::to_vec(&SpaceAgentAsk::new(
        view.scope,
        view.space,
        view.agent,
        "installed".into(),
    ))
    .unwrap();
    let ask = format!("{peer}/ask");
    let reply = post!(other, &ask, question.clone());
    assert_eq!(reply.response.status(), 200);
    assert!(reply.mention.is_some());
    assert_eq!(post!(other, &ask, question).response.status(), 403);
    let ticket = permission(post!(owner, "access", body()), Kind::Granted);
    chat.unshare_fixture(&local, other.target.human, admission);
    assert_eq!(
        chat.share_fixture(&local, other.target.human, admission),
        room
    );
    assert_eq!(post!(owner, "revoke", ticket).response.status(), 403);
    assert!(
        decode::<SpaceAgentCatalog>(post!(other, "catalog", body()))
            .peers
            .is_empty()
    );
    assert_eq!(post!(other, &path, b"{}".to_vec()).response.status(), 403);
    let _ = permission(post!(owner, "access", body()), Kind::Propose);
}
