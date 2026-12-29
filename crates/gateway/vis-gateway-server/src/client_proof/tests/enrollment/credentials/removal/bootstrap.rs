mod controller;
mod registry;
use super::*;
use crate::client_proof::session::steering::{
    bootstrap::{Assignment, Service},
    delivery, scope_key,
};
use crate::identity_files::bootstrap::SteeringStorage;
use std::{num::NonZeroU64, os::unix::fs::DirBuilderExt, path::Path};

pub(super) async fn exercise<'a>(
    sessions: &'a Sessions<'a, Host>,
    owner: &Client<'_, Host>,
    other: &Client<'_, Host>,
    host: &'a delivery::Host<'a>,
    id: &'a str,
    home: &Path,
    epoch: NonZeroU64,
) {
    use super::steering::executor::{authorization, local_model, packet};
    use crate::client_proof::portal::steering::Path as Action;
    use crate::client_proof::session::steering::{
        Origin, Right,
        bootstrap::{Selection, Slot},
        executor::Model,
    };
    use vis_store::SessionStore;
    let author = vis_store::MessageAuthors::member(
        id,
        &sessions
            .members
            .owner(other.target.gateway, other.target.human)
            .unwrap(),
    );
    let (gateway, provider) = local_model(crate::store::turns::authors::framed(
        Some(&author),
        "installed",
    ));
    let runtime = sessions.store.session_get(id).unwrap().unwrap().runtime_id;
    let (mut chat, local) =
        crate::store::project_admin::note_share::tests::direct_chat(&home.join("installed-chat"));
    let admission = other
        .authority
        .registry(|registry| Ok(registry.admission))
        .unwrap();
    let room = chat.share_fixture(&local, other.target.human, admission);
    let route = || delivery::Route {
        sender: other.target.human,
        origin: Origin::Space(room.clone()),
        epoch,
        model: Model {
            runtime: &runtime,
            create_note: false,
            provider_id: "local",
            account: None,
            accepts: &|_| false,
            permits_generated: &|_, _| false,
            gateway: &gateway,
            provider: &provider,
            name: "local",
        },
        destination: delivery::Destination::History,
    };
    let db = home.join("assignment-db");
    let anchor = home.join("assignment-anchor");
    for path in [&db, &anchor] {
        std::fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let assignment = |generation| Assignment {
        session: id,
        personal: None,
        database: &db,
        anchor: &anchor,
        executor: NonZeroU64::new(generation).unwrap(),
    };
    const ORIGIN: &str = "https://test.invalid";
    let listener = if std::env::var_os("VIS_TEST_SPACE_AGENT").as_deref()
        == Some(std::ffi::OsStr::new("controller"))
    {
        Some(
            tokio::net::TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0))
                .await
                .unwrap(),
        )
    } else {
        None
    };
    let origin = listener
        .as_ref()
        .map(|l| format!("https://{}", l.local_addr().unwrap()));
    let mut service = Service::default();
    assert!(service.running().is_none());
    assert!(
        service
            .install(sessions, owner, host, assignment(1), ORIGIN, Vec::new())
            .is_err()
    );
    for path in [&db, &anchor] {
        assert_eq!(path.read_dir().unwrap().count(), 0);
    }
    SteeringStorage::provision(
        &db,
        &anchor,
        owner.target.gateway,
        scope_key(owner.target, id, None),
    )
    .unwrap();
    assert!(
        service
            .install(sessions, other, host, assignment(1), ORIGIN, Vec::new())
            .is_err()
    );
    assert!(
        service
            .install(
                sessions,
                owner,
                host,
                assignment(1),
                "http://test.invalid",
                Vec::new()
            )
            .is_err()
    );
    service
        .install(
            sessions,
            owner,
            host,
            assignment(1),
            origin.as_deref().unwrap_or(ORIGIN),
            Vec::new(),
        )
        .unwrap();
    assert!(
        service
            .install(sessions, owner, host, assignment(2), ORIGIN, Vec::new())
            .is_err()
    );
    assert!(
        Service::default()
            .install(sessions, owner, host, assignment(2), ORIGIN, Vec::new())
            .is_err()
    );
    let Some(active) = service.running() else {
        unreachable!()
    };
    active.with_desk(|desk| desk.review(owner)).unwrap();
    assert!(active.configure(other, vec![]).is_err());
    active.configure(owner, vec![]).unwrap();
    active.with_desk(|desk| {
        steering::share(
            desk,
            owner,
            other,
            Origin::Space(room.clone()),
            &[Right::Send],
        );
    });
    if let Some(listener) = listener {
        active.configure(owner, vec![route()]).unwrap();
        controller::serve(listener, active, owner, other, &mut chat, &room).await;
        return;
    }
    active
        .with_desk(|desk| desk.attach(owner, &mut chat, &room))
        .unwrap();
    let directory = active.directory();
    let wrong = directory.assignment("unassigned".into());
    let assigned = directory.assignment(id.into());
    assert!(active.serve_one(&mut chat));
    assert!(active.serve_one(&mut chat));
    assert_eq!(wrong.await.unwrap(), None);
    assert_eq!(
        assigned.await.unwrap(),
        Some(sessions.store.steering_assignment(id).unwrap())
    );
    let mut slot = Slot::default();
    let dispatch =
        |active: &mut crate::client_proof::session::steering::bootstrap::Running<'_, Host>,
         chat: &mut crate::store::project_admin::note_share::desk::Desk,
         slot: &mut Slot,
         action,
         body| {
            active
                .dispatch(
                    other,
                    chat,
                    Selection {
                        space: &room,
                        message: None,
                        slot,
                    },
                    &packet(action, &authorization(other), body),
                )
                .unwrap()
        };
    let offer =
        |active: &mut crate::client_proof::session::steering::bootstrap::Running<'_, Host>,
         chat: &mut crate::store::project_admin::note_share::desk::Desk,
         slot: &mut Slot| {
            let reply = dispatch(active, chat, slot, Action::Offer, b"{}".to_vec());
            assert_eq!(reply.response.status(), hyper::StatusCode::OK);
            let view: vis_contract::space_agent::SpaceAgentOffer =
                serde_json::from_slice(reply.response.body()).unwrap();
            vis_codec::json::to_vec(&vis_contract::space_agent::SpaceAgentAsk {
                space: view.space,
                scope: view.scope,
                agent: view.agent,
                message: None,
                question: "installed".into(),
            })
            .unwrap()
        };
    active.configure(owner, vec![route()]).unwrap();
    let old = offer(active, &mut chat, &mut slot);
    active.configure(owner, vec![route()]).unwrap();
    let body = offer(active, &mut chat, &mut slot);
    assert_eq!(
        dispatch(active, &mut chat, &mut slot, Action::Ask, old)
            .response
            .status(),
        hyper::StatusCode::FORBIDDEN
    );
    assert!(!active.serve_one(&mut chat));
    let job = dispatch(active, &mut chat, &mut slot, Action::Ask, body.clone())
        .mention
        .unwrap();
    assert!(
        dispatch(active, &mut chat, &mut slot, Action::Ask, body)
            .mention
            .is_none()
    );
    assert_eq!(
        active.execute(other, &mut chat, &job).await.unwrap(),
        Some(delivery::Delivery::Accepted)
    );
    assert!(active.execute(other, &mut chat, &job).await.is_err());
    assert_eq!(chat.steering_history(other, &room, 0).unwrap().len(), 1);
    let _stale = offer(active, &mut chat, &mut slot);
    service.stop();
    assert!(directory.assignment(id.into()).await.is_err());
    assert!(
        service
            .install(sessions, owner, host, assignment(1), ORIGIN, Vec::new())
            .is_err()
    );
    service
        .install(sessions, owner, host, assignment(2), ORIGIN, Vec::new())
        .unwrap();
    let Some(active) = service.running() else {
        unreachable!()
    };
    active.configure(owner, vec![route()]).unwrap();
    assert!(std::sync::Arc::ptr_eq(&directory, &active.directory()));
    let next = directory.assignment(id.into());
    assert!(active.serve_one(&mut chat));
    assert!(next.await.unwrap().is_some());
    let _fresh = offer(active, &mut chat, &mut slot);
    use crate::client_proof::session::steering::bootstrap::controller::Controller;
    use vis_contract::space_agent::{SpaceAgentChange, SpaceAgentListing};
    let mut control = Controller::new(room.clone(), "Planner".into()).unwrap();
    let post = |path: &str, body| {
        let mut req = packet(Action::Offer, &authorization(owner), body);
        *req.uri_mut() = path.parse().unwrap();
        req
    };
    let listing = post("/list", b"{}".to_vec());
    let response = control
        .dispatch(active, owner, &mut chat, &listing)
        .unwrap()
        .response;
    let listed: SpaceAgentListing = serde_json::from_slice(response.body()).unwrap();
    assert!(listed.attached);
    let removal = post(
        "/detach",
        vis_codec::json::to_vec(&SpaceAgentChange {
            ticket: listed.ticket,
        })
        .unwrap(),
    );
    chat.unshare_fixture(&local, other.target.human, admission);
    assert_eq!(
        control
            .dispatch(active, owner, &mut chat, &listing)
            .unwrap()
            .response
            .status(),
        403
    );
    assert_eq!(
        control
            .dispatch(active, owner, &mut chat, &removal)
            .unwrap()
            .response
            .status(),
        200
    );
    assert_eq!(
        control
            .dispatch(active, owner, &mut chat, &removal)
            .unwrap()
            .response
            .status(),
        403
    );
    assert!(
        active
            .with_desk(|d| d.attachments(owner))
            .unwrap()
            .is_empty()
    );
    assert!(
        active
            .with_desk(|d| d.check(other, id, &Origin::Space(room.clone()), Right::Send))
            .is_err()
    );

    service.stop();
    registry::exercise(sessions, owner, other, id, home, host.base, route().model);
    assert!(
        service
            .install(sessions, owner, host, assignment(1), ORIGIN, Vec::new())
            .is_err()
    );
}
