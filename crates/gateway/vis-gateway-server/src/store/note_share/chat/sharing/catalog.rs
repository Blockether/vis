//! Revalidate the exact session catalog before releasing its prepared bytes.
use super::{Caller, Channel, Checked, Desk, IdentityId, Invalid, Room};
use crate::store::project_admin::note_share::desk::chat::Permit;
use std::sync::{Arc, Mutex, Weak};
use vis_contract::space_sharing::SpaceSessions;
use vis_gateway_core::membership::Role;

pub(crate) struct Catalog {
    desk: Weak<Mutex<Desk>>,
    caller: Arc<Caller>,
    permit: Permit,
    row: String,
    issued: SpaceSessions,
}

impl Catalog {
    pub(crate) fn new(
        desk: Weak<Mutex<Desk>>,
        caller: Arc<Caller>,
        permit: Permit,
        row: String,
        issued: SpaceSessions,
    ) -> Self {
        Self {
            desk,
            caller,
            permit,
            row,
            issued,
        }
    }

    pub(crate) fn deliver<T>(&self, release: impl FnOnce() -> T) -> Option<T> {
        let desk = self.desk.upgrade()?;
        let mut desk = desk.lock().ok()?;
        let permit = &self.permit;
        let [room] = permit.rooms.as_slice() else {
            return None;
        };
        let caller = &self.caller;
        let me = caller.target.human;
        let parties = caller.people.parties(caller.target).ok()?;
        caller
            .authority
            .interactive_registry(
                &caller.credential,
                caller.target,
                &parties,
                |proof, roster| {
                    for (id, admission) in &permit.people {
                        if roster.person(*id)?.admission != *admission {
                            return Err(Invalid);
                        }
                    }
                    if roster.person(me)?.role == Role::Guest {
                        return Err(Invalid);
                    }
                    crate::host::hand_over(|| {
                        if *permit.version.lock() != permit.at {
                            return Err(Invalid);
                        }
                        if room.local.is_some() {
                            let id = room.space.as_str().to_owned();
                            let rooms = desk.direct(roster, me, Some(&id))?;
                            let [current] = rooms.as_slice() else {
                                return Err(Invalid);
                            };
                            if current.audience != room.audience {
                                return Err(Invalid);
                            }
                        }
                        desk.mirror_sessions(room, me, &self.row, &self.issued, || {
                            proof.current().then(release).ok_or(Invalid)
                        })
                    })
                },
            )
            .ok()
    }
}

impl Desk {
    // Both callers hold the desk, authority and project fences in that order.
    pub(in super::super) fn shared_sessions(
        &mut self,
        room: &Channel,
        me: IdentityId,
        row: &str,
    ) -> Checked<SpaceSessions> {
        self.with_shared_sessions(room, me, row, Ok)
    }

    fn mirror_sessions<T>(
        &mut self,
        room: &Channel,
        me: IdentityId,
        row: &str,
        issued: &SpaceSessions,
        deliver: impl FnOnce() -> Checked<T>,
    ) -> Checked<T> {
        self.with_shared_sessions(room, me, row, |current| {
            if &current != issued {
                return Err(Invalid);
            }
            deliver()
        })
    }

    fn with_shared_sessions<T>(
        &mut self,
        room: &Channel,
        me: IdentityId,
        row: &str,
        finish: impl FnOnce(SpaceSessions) -> Checked<T>,
    ) -> Checked<T> {
        if !self.sharing_owner(me, row)? {
            return Err(Invalid);
        }
        let access = self
            .chat
            .sharing
            .access(&self.main, room.local.as_deref())?;
        let room = Room::new(room, me, &access, &self.main, &self.spaces)?;
        let own = self.sharing_choices(row)?;
        let linked = self
            .chat
            .sharing
            .store
            .linked(&self.spaces, &room.channel.space);
        let main = self.main.share();
        let sessions: Vec<_> = own
            .iter()
            .chain(linked.iter().map(|(sid, _)| sid))
            .map(|sid| (&main, sid.as_str()))
            .chain(
                room.channel
                    .link
                    .iter()
                    .flat_map(|link| link.sessions(&main)),
            )
            .collect();
        // Pin before reading titles and rights. A Council room must also still
        // have a live anchor after taking those pins.
        vis_store_sqlite::handoff::with_session_pins(&sessions, |_| {
            if !room.channel.live(&main) {
                return Err(Invalid);
            }
            let mut sessions = Vec::new();
            for sid in &own {
                if let Some(eligible) = self.sharing_eligible(&room, sid, me, Some(row))?
                    && let Some(view) = self.sharing_view(&room, sid, eligible)?
                {
                    sessions.push(view);
                }
            }
            for (sid, owner) in &linked {
                if *owner != room.actor
                    && let Some(eligible) = self.sharing_linked(&room, sid, *owner)?
                    && let Some(view) = self.sharing_view(&room, sid, eligible)?
                {
                    sessions.push(view);
                }
            }
            finish(SpaceSessions { sessions })
        })
        .map_err(|_| Invalid)?
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::client_proof::tests::{pair, verified_genesis};
    use crate::store::project_admin::note_share::desk;
    use std::{sync::mpsc, time::Duration};
    use vis_contract::space_sharing::{SpacePermissionState, SpaceShare, SpaceShareAction};
    use vis_crypto::genesis::Kind;
    use vis_store::{NavigationStore, NewProject, NewSession, SessionStore};
    use vis_store_sqlite::{SqliteStore, ownership::session::MAIN_OWNER, spaces::sharing::Change};

    #[test]
    fn session_catalog_refuses_a_prepared_response_after_move_revoke_or_archive() {
        let (_, home) = crate::host::runtime::scratch::create("vis-test-catalog-").unwrap();
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let owner = verified_genesis(Kind::Human, pair(3), pair(4))
            .human_id()
            .unwrap();
        let member = verified_genesis(Kind::Human, pair(5), pair(6))
            .human_id()
            .unwrap();
        let mut spaces = desk::spaces(&home, &host).unwrap();
        let main = SqliteStore::memory().unwrap();
        let local = main.space_create(None, "Test space", None).unwrap();
        spaces
            .direct_grant(&local.id, &[3; 32], member.id().as_bytes(), &[4; 32])
            .unwrap();
        let rooms = spaces.direct_rooms().unwrap();
        let [direct] = rooms.as_slice() else {
            panic!("one room")
        };
        let space = direct.space.clone();
        let room = Channel {
            link: None,
            local: Some(local.id),
            name: local.name,
            people: vec![owner.id(), member.id()],
            audience: vec![[1; 32], [2; 32]],
            space,
        };
        let sid = main
            .session_create(&NewSession {
                root: home.to_str().unwrap().into(),
                title: Some("Fixture".into()),
                claimed: Some(true),
                ..Default::default()
            })
            .unwrap();
        let mut desk = Desk::new(
            host,
            owner,
            (main.share(), SqliteStore::memory().unwrap()),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let issue = |desk: &mut Desk| desk.shared_sessions(&room, owner.id(), MAIN_OWNER).unwrap();
        let issued = issue(&mut desk);
        assert_eq!(issued.sessions.len(), 1);
        assert!(
            desk.mirror_sessions(&room, owner.id(), MAIN_OWNER, &issued, || Ok(()))
                .is_ok()
        );

        let project = main
            .project_create(&NewProject {
                name: "Fixture project".into(),
                root: Some(home.to_str().unwrap().into()),
                ..Default::default()
            })
            .unwrap();
        main.session_set_project(&sid, Some(&project.id)).unwrap();
        assert!(
            desk.mirror_sessions(&room, owner.id(), MAIN_OWNER, &issued, || Ok(()))
                .is_err()
        );
        let moved = issue(&mut desk);
        let ([before], [after]) = (issued.sessions.as_slice(), moved.sessions.as_slice()) else {
            panic!("one session before and after the move")
        };
        assert_ne!(before.revision, after.revision);

        assert_revoke_blocks_delivery(&mut desk, &room, owner.id(), member.id(), &sid);
        let active = issue(&mut desk);
        let (archived, done) = mpsc::channel();
        let mut worker = None;
        let bytes = serde_json::to_vec(&active).unwrap();
        let mut pending = Some(bytes.clone());
        let delivered = desk
            .mirror_sessions(&room, owner.id(), MAIN_OWNER, &active, || {
                let other = main.share();
                let id = sid.clone();
                let (started, ready) = mpsc::channel();
                worker = Some(std::thread::spawn(move || {
                    started.send(()).unwrap();
                    archived
                        .send(other.session_set_archived(&id, true))
                        .unwrap();
                }));
                ready.recv_timeout(Duration::from_secs(5)).unwrap();
                assert!(matches!(
                    done.recv_timeout(Duration::from_millis(50)),
                    Err(mpsc::RecvTimeoutError::Timeout)
                ));
                pending.take().ok_or(Invalid)
            })
            .unwrap();
        assert_eq!(delivered, bytes);
        assert!(pending.is_none());
        worker.unwrap().join().unwrap();
        assert!(done.recv().unwrap().unwrap().is_some());
        assert!(
            desk.mirror_sessions(&room, owner.id(), MAIN_OWNER, &active, || Ok(()))
                .is_err()
        );
        assert!(issue(&mut desk).sessions.is_empty());
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    }

    fn assert_revoke_blocks_delivery(
        desk: &mut Desk,
        room: &Channel,
        owner: IdentityId,
        member: IdentityId,
        sid: &str,
    ) {
        let issue = |desk: &mut Desk| desk.shared_sessions(room, owner, MAIN_OWNER).unwrap();
        let change = |desk: &mut Desk, action, human| {
            let issued = issue(desk);
            let [item] = issued.sessions.as_slice() else {
                panic!("one session")
            };
            let audience = super::super::hex(&super::super::digest(&[&room.audience.concat()]));
            let mut input = SpaceShare::new(
                room.space.as_str().to_owned(),
                audience,
                item.session.clone(),
                item.revision.clone(),
                action,
            );
            input.human = human;
            desk.change_session(room, owner, MAIN_OWNER, input).unwrap();
        };
        let member_hex = super::super::hex(member.as_bytes());
        assert!(!issue(desk).sessions[0].send);
        change(desk, SpaceShareAction::Attach, None);
        let attached = issue(desk).sessions.remove(0);
        assert!(attached.mine && attached.send && attached.permissions.is_empty());
        desk.shared_access(
            room,
            owner,
            &attached.session,
            &attached.revision,
            super::super::Right::Send,
        )
        .unwrap();
        change(desk, SpaceShareAction::Invite, Some(member_hex.clone()));
        {
            let access = desk
                .chat
                .sharing
                .access(&desk.main, room.local.as_deref())
                .unwrap();
            let room = Room::new(room, owner, &access, &desk.main, &desk.spaces).unwrap();
            let eligible = desk
                .sharing_eligible(&room, sid, owner, Some(MAIN_OWNER))
                .unwrap()
                .unwrap();
            let scope = eligible.scope(&room, sid);
            let store = &mut desk.chat.sharing.store;
            let grants = store.grants(&desk.spaces, scope, room.actor).unwrap();
            let [invite] = grants.as_slice() else {
                panic!("one invitation")
            };
            store
                .change(
                    &mut desk.spaces,
                    scope,
                    invite.recipient,
                    Change::Accept { invite: invite.id },
                )
                .unwrap();
        }
        let granted = issue(desk);
        let [shared] = granted.sessions.as_slice() else {
            panic!("one shared session")
        };
        assert!(
            matches!(shared.permissions.as_slice(), [permission] if permission.state == SpacePermissionState::Granted)
        );
        change(desk, SpaceShareAction::Revoke, Some(member_hex));
        assert!(
            desk.mirror_sessions(room, owner, MAIN_OWNER, &granted, || Ok(()))
                .is_err()
        );
        assert!(matches!(issue(desk).sessions.as_slice(), [item] if item.permissions.is_empty()));
    }
}
