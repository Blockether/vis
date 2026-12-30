use super::*;
use crate::client_proof::{session, tests::enrollment::credentials::council};
use crate::store::project_admin::note_share::desk::{self, Action as Invite, Reply, Seat};
use vis_contract::space_sharing::{SpaceRight, SpaceShareAction, SpaceSharing};
use vis_store_sqlite::ownership::session::MAIN_OWNER;

#[test]
fn a_restored_council_anchor_does_not_revive_a_direct_grant() {
    council::with_people(|clients, [member, owner]| {
        let (_, home) = crate::host::runtime::scratch::create("vis-test-council-anchor-").unwrap();
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let subject = session::label(host.id(), member.id());
        let fixture = CouncilFixture::for_subject([owner.id(), member.id()], &subject);
        let member_row = provision(&fixture.main, &subject).unwrap();
        let anchor = fixture.main_session();
        fixture.named_session(Some("Direct target"));
        let spaces = desk::spaces(&home, &host).unwrap();
        let main = fixture.main.share();
        let mut desk = Desk::new(
            host,
            owner,
            (main.share(), SqliteStore::memory().unwrap()),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let link = fixture.session.clone();
        let seat = Seat {
            person: member,
            place: home.to_str().unwrap().into(),
            store: fixture.personal.share(),
            owner: fixture.member.row.clone(),
            project: fixture.project.clone(),
            root: "/personal".into(),
            session: link.clone(),
        };
        let (author, reader) = (clients.client(0), clients.client(1));
        assert!(matches!(
            desk.author(&author, seat, Invite::Invite),
            Ok(Reply::Pending)
        ));
        let Reply::Ticket(ticket, _) = desk.reader(&reader, &link, Invite::Check).unwrap() else {
            panic!("missing invitation");
        };
        let selection = std::slice::from_ref(&anchor);
        assert!(matches!(
            desk.reader(&reader, &link, Invite::Decide(&ticket, Some(selection))),
            Ok(Reply::Joined)
        ));

        let room = |desk: &mut Desk| -> Result<Channel> {
            let room = desk.room(&author, &link)?;
            Ok(Channel {
                space: room.space.clone(),
                local: None,
                name: "Council".into(),
                people: room.people.to_vec(),
                audience: vec![[1; 32], [2; 32]],
                link: Some(room),
            })
        };
        author.authority.test_busy_at(0);
        assert!(
            room(&mut desk).is_err_and(|error| login_busy(&error)),
            "joined-room login contention must not become a closed room"
        );
        assert!(author.authority.test_busy_at(-1));
        let first = room(&mut desk).unwrap();
        let space = first.space.as_str().to_owned();
        let targeted = SpaceWrite {
            space: space.clone(),
            audience: String::new(),
            text: "Check the input".into(),
            attachments: None,
            mentions: vec![],
            request: "77777777-2222-4333-8444-555555555555".into(),
            session: Some("shared-session".into()),
            revision: Some("sharing-revision".into()),
        };
        let ordinary = SpaceWrite {
            session: None,
            revision: None,
            ..targeted.clone()
        };
        let direct = vis_contract::space_sharing::SpaceSessionTurn {
            space: space.clone(),
            audience: targeted.audience.clone(),
            session: targeted.session.clone().unwrap(),
            revision: targeted.revision.clone().unwrap(),
            request: targeted.request.clone(),
            text: targeted.text.clone(),
        };
        for (client, action) in [
            (&author, Action::Write(targeted)),
            (&reader, Action::SessionTurn(direct)),
        ] {
            client.authority.test_busy_at(0);
            let mut waiting = desk.prepare_chat(client, action).unwrap();
            assert!(matches!(
                desk.prepare_chat_admission(client, &mut waiting),
                Err(RegistryAccess::Busy)
            ));
            assert!(client.authority.test_busy_at(-1));
            assert!(waiting.rooms.is_none());
            assert!(desk.prepare_chat_admission(client, &mut waiting).is_ok());
            let rooms = waiting.rooms.unwrap();
            assert_eq!(rooms.wanted.as_deref(), Some(space.as_str()));
            assert_eq!(rooms.links.len(), 1);
        }
        author.authority.test_busy_at(0);
        let waiting = desk.prepare_chat(&author, Action::Write(ordinary)).unwrap();
        assert!(author.authority.test_busy_at(-1));
        assert!(waiting.rooms.unwrap().links.is_empty());

        let view = |desk: &mut Desk, human: IdentityId, row: &str| {
            desk.shared_sessions(&first, human, row)
                .unwrap()
                .sessions
                .into_iter()
                .find(|view| view.title == "Direct target")
                .unwrap()
        };
        let change = |view: SpaceSharing, action, right, human| SpaceShare {
            space: first.space.as_str().to_owned(),
            audience: hex(&digest(&[&first.audience.concat()])),
            session: view.session,
            revision: view.revision,
            action,
            right,
            human,
        };
        let member_id = member.id();
        let owner_id = owner.id();
        let attached = change(
            view(&mut desk, owner_id, MAIN_OWNER),
            SpaceShareAction::Attach,
            None,
            None,
        );
        desk.change_session(&first, owner_id, MAIN_OWNER, attached)
            .unwrap();
        let invited = change(
            view(&mut desk, owner_id, MAIN_OWNER),
            SpaceShareAction::Invite,
            Some(SpaceRight::Direct),
            Some(hex(member_id.as_bytes())),
        );
        desk.change_session(&first, owner_id, MAIN_OWNER, invited)
            .unwrap();
        let accepted = change(
            view(&mut desk, member_id, &member_row),
            SpaceShareAction::Accept,
            Some(SpaceRight::Direct),
            None,
        );
        desk.change_session(&first, member_id, &member_row, accepted)
            .unwrap();
        let grant = view(&mut desk, member_id, &member_row);
        let request = |desk: &mut Desk, current: &Channel| {
            desk.shared_access(
                current,
                member_id,
                &grant.session,
                &grant.revision,
                Right::Direct,
            )
        };
        assert!(request(&mut desk, &first).is_ok());
        let epoch = desk.spaces.chat_membership_epoch(&first.space).unwrap();

        main.session_set_archived(&anchor, true).unwrap();
        main.session_set_archived(&anchor, false).unwrap();
        let fresh = room(&mut desk);
        assert!(
            !fresh.is_ok_and(|room| request(&mut desk, &room).is_ok()),
            "a fresh Direct request reused a grant after the sole anchor was restored"
        );
        assert!(desk.spaces.chat_membership_epoch(&first.space).unwrap() > epoch);

        let space = first.space.as_str();
        let Reply::Editing { ticket, linked, .. } =
            desk.reader(&reader, &link, Invite::Manage(space)).unwrap()
        else {
            panic!("missing edit");
        };
        assert!(linked.is_empty());
        assert!(matches!(
            desk.reader(&reader, &link, Invite::Replace(&ticket, selection)),
            Ok(Reply::Updated)
        ));
        let restored = room(&mut desk).unwrap();
        assert!(request(&mut desk, &restored).is_err());
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    });
}
