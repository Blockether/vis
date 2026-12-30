use super::*;

#[test]
fn each_wire_right_invites_only_the_corresponding_right() {
    let recipient = [1; 32];
    let cases = [
        (None, Right::Send),
        (Some(SpaceRight::Send), Right::Send),
        (Some(SpaceRight::Direct), Right::Direct),
        (Some(SpaceRight::Read), Right::Read),
        (Some(SpaceRight::Interrupt), Right::Interrupt),
        (Some(SpaceRight::Approve), Right::Approve),
    ];
    for (wire, expected) in cases {
        let right = requested_right(wire);
        assert_eq!(right, expected);
        assert!(matches!(
            grant_change(SpaceShareAction::Invite, recipient, right, &[]),
            Ok(Change::Invite { recipient: who, right }) if who == recipient && right == expected
        ));
        assert_eq!(requested_right(permission_right(right)), right);
    }
}

#[test]
fn only_the_callers_granted_send_right_enables_room_addressing() {
    let actor = [1; 32];
    let mut row = Grant {
        id: [4; 32],
        recipient: actor,
        right: Right::Send,
        state: GrantState::Pending,
    };
    assert!(!can_send(actor, &row));
    row.state = GrantState::Granted;
    assert!(can_send(actor, &row));
    assert!(!can_send([2; 32], &row));
    for right in [Right::Direct, Right::Read, Right::Interrupt, Right::Approve] {
        row.right = right;
        assert!(!can_send(actor, &row));
        assert!(permission_right(right).is_some());
    }
}

#[test]
fn grant_changes_cannot_use_another_right_or_state() {
    use SpaceShareAction::{Accept, Cancel, Decline, Leave, Revoke};

    let recipient = [1; 32];
    let invite = Grant {
        id: [3; 32],
        recipient,
        right: Right::Direct,
        state: GrantState::Pending,
    };
    let grant = Grant {
        id: [4; 32],
        right: Right::Read,
        state: GrantState::Granted,
        ..invite
    };
    let rows = [invite, grant];
    assert!(matches!(
        grant_change(Decline, recipient, Right::Direct, &rows),
        Ok(Change::Decline { invite: id }) if id == invite.id
    ));
    assert!(matches!(
        grant_change(Cancel, recipient, Right::Direct, &rows),
        Ok(Change::Cancel { invite: id }) if id == invite.id
    ));
    assert!(matches!(
        grant_change(Leave, recipient, Right::Read, &rows),
        Ok(Change::Leave { grant: id }) if id == grant.id
    ));
    assert!(matches!(
        grant_change(Revoke, recipient, Right::Read, &rows),
        Ok(Change::Revoke { grant: id }) if id == grant.id
    ));
    for action in [Accept, Decline, Cancel, Revoke, Leave] {
        assert!(grant_change(action, recipient, Right::Send, &rows).is_err());
    }
    for action in [Accept, Decline, Cancel] {
        assert!(grant_change(action, recipient, Right::Read, &rows).is_err());
    }
    for action in [Revoke, Leave] {
        assert!(grant_change(action, recipient, Right::Direct, &rows).is_err());
    }
}
