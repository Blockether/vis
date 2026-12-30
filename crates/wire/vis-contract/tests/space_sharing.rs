//! The private identity chat records match the contract fixture.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::Value;
use vis_contract::space_sharing::{
    SpaceMessage, SpaceOpen, SpacePosted, SpaceRight, SpaceRoom, SpaceSessionHistory,
    SpaceSessionRef, SpaceSessionTurn, SpaceSessions, SpaceShare, SpaceShareAction, SpaceShared,
    SpaceTurn, SpaceWrite,
};

const SAMPLE: &str = include_str!("../../../../contract/fixtures/space-sharing.json");

fn assert_wire<T: DeserializeOwned + Serialize>(rows: &Value, name: &str) -> T {
    let input = rows.get(name).unwrap();
    let decoded: T = serde_json::from_value(input.clone()).unwrap();
    assert_eq!(&serde_json::to_value(&decoded).unwrap(), input);
    decoded
}

#[test]
fn chat_session_sharing_round_trips() {
    let rows = serde_json::from_str(SAMPLE).unwrap();
    assert_wire::<SpaceRoom>(&rows, "space_room");
    let catalog = assert_wire::<SpaceSessions>(&rows, "space_sessions");
    let share = assert_wire::<SpaceShare>(&rows, "space_share");
    assert_eq!(share.action, SpaceShareAction::Invite);
    assert_eq!(catalog.sessions[0].session, share.session);
    assert_wire::<SpaceShared>(&rows, "space_shared");
    let mut write = assert_wire::<SpaceWrite>(&rows, "space_write");
    assert!(write.session.is_none());
    assert!(write.revision.is_none());
    write.session = Some(share.session);
    write.revision = Some(share.revision);
    assert_eq!(
        serde_json::from_value::<SpaceWrite>(serde_json::to_value(&write).unwrap()).unwrap(),
        write
    );
    assert_wire::<SpacePosted>(&rows, "space_posted");
    assert_wire::<SpaceMessage>(&rows, "space_message");
    assert_eq!(assert_wire::<SpaceOpen>(&rows, "space_open").index, Some(0));
}

#[test]
fn direct_session_records_round_trip() {
    let rows = serde_json::from_str(SAMPLE).unwrap();
    let reference = assert_wire::<SpaceSessionRef>(&rows, "space_session_ref");
    let request = assert_wire::<SpaceSessionTurn>(&rows, "space_session_turn");
    let receipt = assert_wire::<SpaceTurn>(&rows, "space_turn");
    let history = assert_wire::<SpaceSessionHistory>(&rows, "space_session_history");
    assert_eq!(request.session, reference.session);
    assert_eq!(receipt.id, history.turns[0].id);
    assert!(history.turns[0].answer.is_none());
}

#[test]
fn a_share_names_an_independent_right_or_omits_it() {
    let rows = serde_json::from_str(SAMPLE).unwrap();
    let mut share = assert_wire::<SpaceShare>(&rows, "space_share");
    let catalog = assert_wire::<SpaceSessions>(&rows, "space_sessions");
    assert!(share.right.is_none());
    assert!(catalog.sessions[0].permissions[0].right.is_none());
    share.right = Some(SpaceRight::Direct);
    let value = serde_json::to_value(&share).unwrap();
    assert_eq!(value.get("right").unwrap(), "direct");
    assert_eq!(serde_json::from_value::<SpaceShare>(value).unwrap(), share);
}

#[test]
fn room_requests_refuse_fields_from_the_old_protocol() {
    let mut rows: Value = serde_json::from_str(SAMPLE).unwrap();
    let mut room = rows.as_object_mut().unwrap().remove("space_room").unwrap();
    room.as_object_mut()
        .unwrap()
        .insert("handle".into(), "legacy".into());
    assert!(serde_json::from_value::<SpaceRoom>(room).is_err());
}
