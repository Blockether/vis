//! FUZZ-03A target: the artifact snapshots. The budgets come from the FUZZ-01
//! pilot. The code accepts a snapshot only for a valid publisher, name, media
//! type and length, and a descriptor only for exactly its bytes. The target
//! asserts a property of every accepted input and lets no malformed input
//! panic.

use std::num::NonZeroU64;

use vis_gateway_core::council::artifact::Snapshot;
use vis_gateway_core::membership::Actor;

/// Artifact snapshots. The input is three length-prefixed segments: the name,
/// the media type and the bytes of the first snapshot. What follows is the
/// bytes of the proposed successor. The publisher is the verified local user.
#[expect(
    clippy::expect_used,
    reason = "The first revision is one and always has a successor"
)]
pub fn artifact_manifest(data: &[u8]) {
    let mut rest = data;
    let Some(name) = take(&mut rest) else {
        return;
    };
    let Some(media_type) = take(&mut rest) else {
        return;
    };
    let Some(bytes) = take(&mut rest) else {
        return;
    };
    let name = String::from_utf8_lossy(name);
    let media_type = String::from_utf8_lossy(media_type);
    let alice = Actor::User {
        audience: "local",
        subject: "alice",
    };
    let Some(first) = Snapshot::first("local", alice, &name, &media_type, bytes) else {
        return;
    };
    check(&first, &name, &media_type, bytes, NonZeroU64::MIN);
    check_content(&first, bytes, rest);

    // The same user proposes the successor, which keeps the name and the
    // publisher and takes the next revision.
    let next_revision = first
        .descriptor()
        .revision()
        .checked_add(1)
        .expect("revision one has a successor");
    if let Some(next) = first.next(alice, &media_type, rest) {
        check(&next, &name, &media_type, rest, next_revision);
    }
    // Another user, or this user at another gateway, proposes nothing.
    let bob = Actor::User {
        audience: "local",
        subject: "bob",
    };
    assert!(
        first.next(bob, &media_type, rest).is_none(),
        "another user proposed a snapshot"
    );
    let elsewhere = Actor::User {
        audience: "other",
        subject: "alice",
    };
    assert!(
        first.next(elsewhere, &media_type, rest).is_none(),
        "another gateway proposed a snapshot"
    );
    assert!(
        Snapshot::first("local", elsewhere, "report.csv", "text/csv", b"x").is_none(),
        "a user of another gateway started a snapshot"
    );
}

fn check_content(first: &Snapshot, bytes: &[u8], rest: &[u8]) {
    // The descriptor verifies its own bytes and no other bytes: not the
    // proposed successor when it differs, not the same bytes with one byte
    // changed, shortened by one byte or extended by one byte.
    let descriptor = first.descriptor();
    assert!(
        rest == bytes || !descriptor.verifies(rest),
        "the descriptor verified other bytes"
    );
    if let Some(byte) = bytes.first() {
        let mut changed = bytes.to_vec();
        if let Some(head) = changed.first_mut() {
            *head ^= 1;
        }
        assert!(
            !descriptor.verifies(&changed),
            "the descriptor verified changed bytes"
        );
        let mut shorter = bytes.to_vec();
        shorter.pop();
        assert!(
            !descriptor.verifies(&shorter),
            "the descriptor verified shorter bytes"
        );
        let mut longer = bytes.to_vec();
        longer.push(*byte);
        assert!(
            !descriptor.verifies(&longer),
            "the descriptor verified longer bytes"
        );
    }
}

/// Take one length-prefixed segment. A truncated segment ends the input.
fn take<'a>(rest: &mut &'a [u8]) -> Option<&'a [u8]> {
    let (len, tail) = rest.split_first_chunk::<2>()?;
    let (segment, tail) = tail.split_at_checked(usize::from(u16::from_be_bytes(*len)))?;
    *rest = tail;
    Some(segment)
}

/// An accepted snapshot describes exactly its own bytes under the accepted
/// name, media type, publisher and revision.
fn check(snapshot: &Snapshot, name: &str, media_type: &str, bytes: &[u8], revision: NonZeroU64) {
    let descriptor = snapshot.descriptor();
    assert!(
        descriptor.verifies(snapshot.bytes()),
        "an accepted snapshot does not verify"
    );
    assert_eq!(
        snapshot.bytes(),
        bytes,
        "an accepted snapshot changed its bytes"
    );
    assert_eq!(
        descriptor.size(),
        bytes.len(),
        "an accepted size differs from its bytes"
    );
    assert_eq!(
        descriptor.name(),
        name,
        "an accepted name differs from its input"
    );
    assert_eq!(
        descriptor.media_type(),
        media_type,
        "an accepted media type differs from its input"
    );
    assert_eq!(
        descriptor.publisher(),
        ("local", "alice"),
        "an accepted publisher differs"
    );
    assert_eq!(
        descriptor.revision(),
        revision,
        "an accepted revision is not the expected one"
    );
}
